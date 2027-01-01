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

// Dazu die Dateien auf der Platte: `#eingebaut` gibt es nur in der echten Standardbibliothek
static w32
qs_vfs_oder_datei_einlesen(BIS_text_t dateiname, BIS_datei_t* erg)
{
    return qs_vfs_datei_einlesen(dateiname, erg) || bis_bs().DateiEinlesen(dateiname, erg);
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
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Dieselbe Datei per #lade und #import (sss-zpmf)"), modul_prüfer_lade_und_import_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Fehler-Propagation und fehlende Datei"), modul_prüfer_fehler_propagation_und_fehlende_datei_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Generische Typen: Modul/Typ[T] (sss-p7o)"), modul_prüfer_generische_typen_aus_modulen_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Gleichnamige Typargumente (sss-1as)"), modul_prüfer_gleichnamige_typargumente_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #parameter: gleiche Werte, gleiches Modul (sss-by8.1)"), modul_prüfer_parameter_ausprägungen_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #parameter: Fehlermeldungen (sss-by8.1)"), modul_prüfer_parameter_fehler_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #parameter: Typen, gleiche Typen, gleiches Modul (sss-by8.2)"), modul_prüfer_typparameter_ausprägungen_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #parameter: Fehlermeldungen zu Typen (sss-by8.2)"), modul_prüfer_typparameter_fehler_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #programmparameter: ein Wert im ganzen Programm (sss-by8.3)"), modul_prüfer_programmparameter_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #programmparameter: Fehlermeldungen (sss-by8.3)"), modul_prüfer_programmparameter_fehler_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Teilprogramme teilen sich Module (sss-ehmn)"), modul_prüfer_vorrat_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #lokal: Zugriff von außen (sss-by8.4)"), modul_prüfer_lokaler_zugriff_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul: Importe sind privat, Vorgaben eines Vertrags, #lade der Bibliothek (sss-by8.8, sss-by8.10)"), modul_prüfer_lokaler_import_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul: Schieben einer Zahl ohne Typ verliert keine Bits (sss-m5q0)"), modul_prüfer_schieben_ohne_typ_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul: Überladungen aus mehreren Modulen (sss-z6f)"), modul_prüfer_überladung_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #lokal: Typen in sichtbaren Signaturen, falsche Stellen (sss-by8.4)"), modul_prüfer_lokale_typen_prüfen, ausgabe);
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
            .inhalt = "G || #import »ring.sss«.\nGib || () -> G/Ring[G32; 3] { ergo G/Mache(). }\n",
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
        "    r2 | G/Ring[G32; G/GRÖSSE] = r1. r2 = W/Gib().\n"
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
            .inhalt = "M || #import »m.sss« { /TIEFE = 8 }.\nGib || () -> M/P { ergo {}. }\n",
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
        "    b | B/P = {}. c | C/P = b. b = Z/Gib().\n"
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
        { "#parameter (A | typ).", SPF_FEHLER_KENNUNG_MODULPARAMETER, "fehlender Standardtyp" },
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

Prüfung_Ergebnis
modul_prüfer_typparameter_ausprägungen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "mt/t.sss",
            .inhalt = "P || schablone { x | G32. }\nZ || vertrag { W || (*ego) -> G32. }\n"
                      "impl Z für P { W || (*ego) -> G32 { ergo ego/x. } }\n",
        },
        {
            .pfad = "mt/m.sss",
            .inhalt = "T || #import »t.sss«.\n#parameter (E | typ | T/Z = T/P; N | N64 = 2).\n"
                      "K || schablone { w | [N]E. }\n",
        },
        { .pfad = "mt/zwei.sss", .inhalt = "T || #import »t.sss«.\nM || #import »m.sss« { /N = 2; /E = T/P }.\nGib || () -> M/K { ergo {}. }\n" },
        { .pfad = "mt/g.sss", .inhalt = "#lade »m.sss«\nX || (k | K) -> N64 { ergo k/w/länge. }\n" },
    };
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 4);
    SEM_t* sem = qs_modul_analysieren(
        &lokal,
        "mt/haupt.sss",
        "T || #import »t.sss«.\n"
        "A || #import »m.sss«.\n"
        "B || #import »m.sss« { /E = T/P }.\n"
        "C || #import »m.sss« { /E = P }.\n"
        "D || #import »m.sss« { /E = Q }.\n"
        "Z || #import »zwei.sss«.\n"
        "G || #import »g.sss«.\n"
        "P || schablone { x | G32. }\n"
        "Q || typ = P.\n"
        "impl T/Z für P { W || (*ego) -> G32 { ergo T/Z/W(ego) - ego/x. } }\n"
        "Ausführen || () -> G32 { c | C/K = {}. d | D/K = c. a | A/K = Z/Gib(). ergo 0. }\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), "Typen als Parameter müssen fehlerfrei sein");
    SEM_symbol_t* a = qs_modul_symbol(sem, "A");
    SEM_symbol_t* b = qs_modul_symbol(sem, "B");
    SEM_symbol_t* c_ = qs_modul_symbol(sem, "C");
    SEM_symbol_t* d = qs_modul_symbol(sem, "D");
    SEM_symbol_t* z = spf_sem_zone_symbol_suchen(qs_modul_symbol(sem, "Z")->zone, bis_text("M"), false);
    TEST_ANNAHME(a->zone == b->zone, "Der ausdrücklich übergebene Standardtyp ergibt dasselbe Modul");
    TEST_ANNAHME(a->zone == z->zone, "Gleiche Typen ergeben auch aus einer anderen Datei dasselbe Modul");
    TEST_ANNAHME(c_->zone == d->zone, "Ein Alias ist derselbe Typ");
    TEST_ANNAHME(a->zone != c_->zone, "Gleichnamige Typen aus verschiedenen Dateien ergeben verschiedene Module");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&lokal.module->import_stapel), "Import-Stapel muss balanciert enden");

    // Die Schlüssel stehen in den Namen der IR: ohne Adressen, also bei jedem Lauf gleich
    w32 ohne_adresse = true;
    for (n64 i = 0; i < bis_sf_anzahl(&lokal.module->module); ++i)
    {
        SPF_modul_t* m = bis_sf_element(&lokal.module->module, i);
        ohne_adresse = ohne_adresse && strstr(m->schlüssel.daten, "0000") == NULL;
    }
    TEST_ANNAHME(ohne_adresse, "Schlüssel nennen Typen mit Namen, nicht mit Adressen");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_typparameter_fehler_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        { .pfad = "me/v.sss", .inhalt = "Z || vertrag { W || (*ego) -> G32. }\n" },
        {
            .pfad = "me/m.sss",
            .inhalt = "V || #import »v.sss«.\n#parameter (E | typ | V/Z = S; N | N64 = 2).\nS || schablone { }\n"
                      "impl V/Z für S { W || (*ego) -> G32 { ergo 1. } }\n"
                      "F || (e | E) -> G32 { ergo e/W(). }\n",
        },
        {
            .pfad = "me/lader.sss",
            .inhalt = "#lade »v.sss«\n#parameter (E | typ | Z = S).\nS || schablone { }\n"
                      "impl Z für S { W || (*ego) -> G32 { ergo 1. } }\nG || (x | ?T | Z) -> G32 { ergo x/W(). }\n",
        },
        { .pfad = "me/frei.sss", .inhalt = "#parameter (E | typ = G32).\nP || (a | E; b | E) -> E { ergo a * b. }\nK || schablone { e | E. }\n" },
        { .pfad = "me/ruf.sss",
          .inhalt = "V || #import »v.sss«.\n#parameter (E | typ | V/Z = S).\nS || schablone { }\n"
                    "impl V/Z für S { W || (*ego) -> G32 { ergo 1. } }\nR || () -> G32 { e | E = {}. ergo e/W(). }\nX || #! R().\n" },
        { .pfad = "me/leer.sss", .inhalt = "#parameter (E | typ = G32).\nKasten || schablone { e | E. }\n" },
        { .pfad = "me/vorgabe.sss", .inhalt = "V || #import »v.sss«.\n#parameter (E | typ | V/Z = G32).\n" },
        { .pfad = "me/keinvertrag.sss", .inhalt = "#parameter (E | typ | G32 = G32).\n" },
    };

    // Jeder Fall ergibt genau einen Fehler, ohne Folgefehler; Hinweise zählen nicht
    static const struct
    {
        const char* kopf;
        g32 kennung;
        const char* text;
    } fälle[] = {
        { "M || #import »m.sss« { /E = G32 }.", SPF_FEHLER_KENNUNG_GENERIK_FEHLER, "»G32« erfüllt den Vertrag »Z« nicht" },
        { "M || #import »m.sss« { /E = X }.\nX || schablone { }", SPF_FEHLER_KENNUNG_GENERIK_FEHLER, "Modulparameter »E«" },
        { "M || #import »vorgabe.sss«.", SPF_FEHLER_KENNUNG_GENERIK_FEHLER, "»G32« erfüllt den Vertrag »Z« nicht" },
        { "M || #import »keinvertrag.sss«.", SPF_FEHLER_KENNUNG_GENERIK_FEHLER, "ist ein Vertrag" },
        { "#lade »v.sss«\nM || #import »lader.sss« { /E = X }.\nX || schablone { }\n"
          "impl Z für X { W || (*ego) -> G32 { ergo 2. } }", SPF_FEHLER_KENNUNG_GENERIK_FEHLER, "aus einer anderen Einbindung von me/v.sss: in me/haupt.sss und in me/lader.sss" },
        { "#lade »v.sss«\nM || #import »lader.sss«.\nX || schablone { }\n"
          "impl Z für X { W || (*ego) -> G32 { ergo 2. } }\nA || () -> G32 { x | X = {}. ergo M/G(x). }",
          SPF_FEHLER_KENNUNG_GENERIK_FEHLER, "zwei verschiedene Verträge" },
        { "M || #import »frei.sss« { /E = X }.\nX || schablone { a | Y. }\nY || schablone { b | *M/K. }",
          SPF_FEHLER_KENNUNG_MODULPARAMETER, "Zyklus: ein hier übergebener Typ braucht selbst etwas aus »M«" },
        { "A || #import »frei.sss« { /E = X }.\nB || #import »frei.sss« { /E = Y }.\n"
          "X || schablone { a | *B/K. }\nY || schablone { b | *A/K. }", SPF_FEHLER_KENNUNG_MODULPARAMETER, "Zyklus" },
        { "#import »leer.sss« { /E = X }.\nX || schablone { k | *Kasten. }", SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP, "Kasten" },
        { "M || #import »frei.sss« { /E = 5 }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "erwartet wird '/Name = Typ'" },
        { "M || #import »frei.sss« { /E = Gibtsnicht }.", SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP, "Gibtsnicht" },
        { "M || #import »frei.sss« { /F = G32 }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "es gibt: E" },
        // Eine Konstante des Moduls ruft eine Methode, die das Modul selbst braucht: unmittelbar, über eine Routine …
        { "M || #import »ruf.sss« { /E = X }.\nV || #import »v.sss«.\nX || schablone { }\n"
          "impl V/Z für X { W || (*ego) -> G32 { ergo M/X. } }", SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST,
          "»X/W« benutzt »M«, und dieses Modul entsteht gerade erst" },
        { "M || #import »ruf.sss« { /E = X }.\nV || #import »v.sss«.\nX || schablone { }\nH || () -> G32 { ergo M/X. }\n"
          "impl V/Z für X { W || (*ego) -> G32 { ergo H(). } }", SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST,
          "»X/W« benutzt »M«, und dieses Modul entsteht gerade erst" },
        // … oder aus einem Import ohne Namen
        { "#import »ruf.sss« { /E = Y }.\nV || #import »v.sss«.\nY || schablone { }\n"
          "impl V/Z für Y { W || (*ego) -> G32 { ergo X. } }", SPF_FEHLER_KENNUNG_AUSDRUCK_NICHT_AUFGELÖST,
          "»Y/W« lässt sich hier nicht prüfen: Unbekannter Bezeichner 'X'" },
        // Kein fremder Code, wie in jeder Konstanten
        { "M || #import »ruf.sss« { /E = X }.\nV || #import »v.sss«.\nX || schablone { }\nC || #bibliothek »c«.\nfremd C { abs || (x | G32) -> G32. }\n"
          "impl V/Z für X { W || (*ego) -> G32 { ergo abs(1). } }", SPF_FEHLER_KENNUNG_BEDINGT_FEHLER, "keinen fremden Code" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 8);
        char quelle[1024];
        snprintf(quelle, sizeof(quelle), "%s\nAusführen || () -> G32 { ergo 0. }\n", fälle[i].kopf);
        SEM_t* sem = qs_modul_analysieren(&lokal, "me/haupt.sss", quelle, true, NULL);
        g32 fehler = 0;
        w32 passt = false;
        for (g32 k = 0; k < bis_feld_anzahl(sem->diagnostik->meldungen); ++k)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, k);
            if (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER)
            {
                fehler += 1;
                passt = passt || (m->fehler->kennung == fälle[i].kennung && strstr(m->fehler->text.daten, fälle[i].text) != NULL);
            }
        }
        TEST_ANNAHME(passt, (char*)fälle[i].text);
        TEST_ANNAHME_GL_G32(1, fehler, (char*)fälle[i].text);
    }

    // Ein fehlerhafter Rumpf, den die Konstante nicht braucht, stört sie nicht; gemeldet wird er nur beim Importeur
    SPF_schöpfer_t daneben = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 8);
    SEM_t* nur_einer = qs_modul_analysieren(&daneben, "me/haupt.sss",
        "M || #import »ruf.sss« { /E = X }.\nV || #import »v.sss«.\nX || schablone { }\n"
        "impl V/Z für X { W || (*ego) -> G32 { ergo 2. } }\nimpl X { Kaputt || (*ego) -> G32 { ergo gibtsnicht. } }\n"
        "Ausführen || () -> G32 { ergo M/X. }\n", true, NULL);
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(nur_einer->diagnostik->meldungen), "Nur der Fehler im Rumpf selbst");

    // Ein Fehler, der erst mit dem übergebenen Typ entsteht, nennt Ausprägung und Import
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 8);
    SEM_t* rumpf = qs_modul_analysieren(&lokal, "me/haupt.sss",
        "G || #import »frei.sss«.\nM || #import »frei.sss« { /E = Text }.\nAusführen || () -> G32 { ergo 0. }\n", true, NULL);
    w32 hinweis = false;
    for (g32 k = 0; k < bis_feld_anzahl(rumpf->diagnostik->meldungen); ++k)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(rumpf->diagnostik->meldungen, k);
        hinweis = hinweis || (strstr(m->fehler->text.daten, "frei.sss{E=Text}") != NULL
            && m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_HINWEIS);
    }
    TEST_ANNAHME(hinweis, "Der Hinweis muss die Ausprägung nennen");
    return prüfung_ergebnis_erfolg();
}

// Bringt ein `#import` ohne Namen eine Datei schon mit, zählt ihr `#lade` nicht noch einmal. Was das Modul seinerseits
// importiert, bringt es nicht mit
Prüfung_Ergebnis
modul_prüfer_lade_und_import_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        { .pfad = "li/a.sss",
          .inhalt = "#lade »teil.sss«\nFELDER || ZUSATZ + 3.\nDing || schablone { wert | [FELDER]G32. }\n"
                    "impl Ding { Erster || (*ego) -> G32 { ergo ego/wert[0]. } }\n"
                    "Neu || () -> Ding { d | Ding = {}. ergo d. }\n#umgebung stufe | G32 = 7.\n" },
        { .pfad = "li/teil.sss", .inhalt = "ZUSATZ || 2.\nHilfe || (x | G32) -> G32 { ergo x + 1. }\n" },
        { .pfad = "li/b.sss", .inhalt = "#import »a.sss«.\nZeig || (d | Ding) -> G32 { x | Ding = d. ergo x/Erster() + Hilfe(1). }\n" },
        { .pfad = "li/c.sss", .inhalt = "#import »a.sss«.\n#import »b.sss«.\nWeiter || (d | Ding) -> G32 { ergo Zeig(d). }\n" },
        { .pfad = "li/par.sss", .inhalt = "#parameter (TIEFE | N64 = 4).\nTief || () -> N64 { ergo TIEFE. }\n" },
        { .pfad = "li/modul.sss", .inhalt = "M || #import »teil.sss«.\n" },
    };
    struct
    {
        const char* kopf;
        const char* rumpf;
        const char* fehler; // NULL: keine Meldung
    } fälle[] = {
        { "#lade »a.sss«\n#import »a.sss«.\n#import »b.sss«.", "ergo Zeig(Neu()) + umgebung/stufe.", NULL },
        { "#import »b.sss«.\n#import »a.sss«.\n#lade »a.sss«", "ergo Zeig(Neu()) + umgebung/stufe.", NULL },
        { "#lade »a.sss«\n#import »a.sss«.", "ergo Neu()/wert[0].", NULL },
        { "#lade »a.sss«\n#lade »b.sss«", "ergo Zeig(Neu()).", NULL },
        { "#lade »a.sss«\n#import »a.sss«.\n#import »c.sss«.", "ergo Weiter(Neu()).", NULL },
        { "#lade »teil.sss«\n#import »a.sss«.\n#import »c.sss«.", "ergo Hilfe(Weiter(Neu())).", NULL },
        { "#lade »a.sss«\nB || #import »b.sss«.", "d | Ding = Neu(). ergo d/Erster().", NULL },
        // Bedingungen und Konstanten werden vor den Importen ausgewertet
        { "#lade »a.sss«\n#import »a.sss«.\n#import »b.sss«.\n#wenn FELDER == 5 { X || 1. }", "ergo X + Zeig(Neu()).", NULL },
        { "#lade »a.sss«\n#import »a.sss«.\n#import »b.sss«.\nX || FELDER * 2.", "f | [X]G32 = {}. ergo f[0].", NULL },
        { "#wenn 1 == 1 { #lade »a.sss« }\n#import »a.sss«.\n#import »b.sss«.", "ergo Zeig(Neu()).", NULL },
        { "#lade »a.sss«\n#wenn FELDER == 5 { #import »a.sss«. #import »b.sss«. }", "ergo Zeig(Neu()).", NULL },
        // Was ein Modul importiert, stößt nirgends an: weder an ein #lade noch an einen eigenen Namen
        { "#lade »teil.sss«\n#import »c.sss«.", "ergo Hilfe(1).", NULL },
        { "#import »b.sss«.\nDing || schablone { x | G32. }", "d | Ding = { /x = 1 }. ergo d/x.", NULL },
        { "#import »modul.sss«.\nM || #import »teil.sss«.", "ergo M/Hilfe(1).", NULL },
        { "#import »modul.sss«.\nM || #import »par.sss«.", "ergo G32(M/Tief()).", NULL },
        // Derselbe Modulname für dasselbe Modul, aus zwei Dateien eines Moduls
        { "#lade »modul.sss«\nM || #import »teil.sss«.", "ergo M/Hilfe(1).", NULL },
        { "#lade »par.sss«\n#import »par.sss«.", "ergo G32(Tief()).", NULL },
        // Weiterhin Fehler: ein eigener gleicher Name, andere Parameterwerte, ein anderes Modul gleichen Namens
        { "#lade »a.sss«\n#import »b.sss«.\nDing || schablone { x | G32. }", "ergo 0.", "'Ding' ist bereits vorhanden" },
        { "#lade »par.sss«\n#import »par.sss« { /TIEFE = 9 }.", "ergo 0.", "'Tief' ist bereits vorhanden" },
        { "#lade »modul.sss«\nM || #import »par.sss«.", "ergo 0.", "'M' ist bereits vorhanden" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, (g32)(sizeof(dateien) / sizeof(dateien[0])));
        char quelle[1024];
        snprintf(quelle, sizeof(quelle), "%s\nAusführen || () -> G32 { %s }\n", fälle[i].kopf, fälle[i].rumpf);
        SEM_t* sem = qs_modul_analysieren(&lokal, "li/haupt.sss", quelle, true, NULL);
        w32 gefunden = false;
        for (g32 k = 0; k < bis_feld_anzahl(sem->diagnostik->meldungen); ++k)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, k);
            gefunden = gefunden || (fälle[i].fehler != NULL && strstr(m->fehler->text.daten, fälle[i].fehler) != NULL);
        }
        if (fälle[i].fehler == NULL)
        {
            TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), (char*)fälle[i].kopf);
        }
        else
        {
            TEST_ANNAHME(gefunden, (char*)fälle[i].kopf);
        }
    }

    // Eine fehlende Datei wird nur einmal gemeldet
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 6);
    SEM_t* fehlt = qs_modul_analysieren(&lokal, "li/haupt.sss",
        "#lade »teil.sss«\n#import »fehlt.sss«.\nAusführen || () -> G32 { ergo 0. }\n", true, NULL);
    g32 anzahl = 0;
    for (g32 k = 0; k < bis_feld_anzahl(fehlt->diagnostik->meldungen); ++k)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(fehlt->diagnostik->meldungen, k);
        anzahl += strstr(m->fehler->text.daten, "fehlt.sss") != NULL ? 1 : 0;
    }
    TEST_ANNAHME_GL_G32(1, anzahl, "Eine fehlende Importdatei muss genau einmal gemeldet werden");
    return prüfung_ergebnis_erfolg();
}

static QS_virtuelle_datei_t qs_programmparameter_dateien[] = {
    {
        .pfad = "pp/m.sss",
        .inhalt = "Stufe || variante { Still. Laut. }\n"
                  "#programmparameter (AN | Bool = unwahr; TIEFE | N64 = 2; STUFE | Stufe = /Still).\n"
                  "#parameter (N | N64 = 1).\n"
                  "P || schablone { x | [TIEFE]G32. }\n",
    },
    // Hängt an TIEFE und wird vor dem Setzen importiert
    { .pfad = "pp/a.sss", .inhalt = "M || #import »m.sss«.\n#wenn M/TIEFE == 7 { ART || 1. } sonst { ART || 2. }\n" },
    { .pfad = "pp/l.sss", .inhalt = "#lade »m.sss«\nGELADEN || TIEFE.\n" },
    { .pfad = "pp/setzt.sss", .inhalt = "M || #import »m.sss« { /AN = wahr }.\n" },
    { .pfad = "pp/lädt.sss", .inhalt = "M || #import »m.sss« { /TIEFE = 7 }.\n" },
};

static g64
qs_programmparameter_wert(SEM_t* sem, const char* modul, const char* name)
{
    SEM_symbol_t* m = qs_modul_symbol(sem, modul);
    SEM_symbol_t* s = m != NULL ? spf_sem_zone_symbol_suchen(m->zone, bis_text((char*)name), false) : NULL;
    return s != NULL ? (g64)s->konst_ganz_wert : -1;
}

Prüfung_Ergebnis
modul_prüfer_programmparameter_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    static const char kopf[] = "A || #import »a.sss«.\nL || #import »l.sss«.\nN3 || #import »m.sss« { /N = 3 }.\n";
    static const char ende[] = "Ausführen || () -> G32 { ergo 0. }\n";
    static const struct
    {
        const char* setzen;
        const char* außen;
        g64 erwartet;
    } fälle[] = {
        { "", NULL, 2 },
        { "S || #import »m.sss« { /TIEFE = 7 }.\n", NULL, 7 },
        { "S || #import »m.sss« { /TIEFE = EIGEN + 3; /N = 5 }.\nEIGEN || 4.\n", NULL, 7 },
        { "S || #import »m.sss« { /TIEFE = #! F() }.\nF || () -> N64 { ergo 7. }\n", NULL, 7 },
        { "S || #import »m.sss« { /TIEFE = 7 }.\nT || #import »m.sss« { /TIEFE = 9 - 2 }.\n", NULL, 7 },
        { "#lade »lädt.sss«\n", NULL, 7 },
        { "#wenn BETRIEBSSYSTEM == BETRIEBSSYSTEM { S || #import »m.sss« { /TIEFE = 7 }. }\n", NULL, 7 },
        { "", "7", 7 },
        { "S || #import »m.sss« { /TIEFE = 3 }.\n", "3 + 4", 7 },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, qs_programmparameter_dateien, 5);
        SPF_diagnostik_t* diagnostik = spf_diagnostik(schöpfer->pspeicher);
        if (fälle[i].außen != NULL)
        {
            SPF_programmparameter_angabe_t angabe = {
                .datei = bis_text("m.sss"),
                .arbeitspfad = bis_text("m.sss"),
                .name = bis_text("TIEFE"),
                .wert = bis_text((char*)fälle[i].außen),
            };
            BIS_text_t meldung = spf_programmparameter_vorgeben(&lokal, bis_text("pp/haupt.sss"), &angabe, diagnostik);
            TEST_ANNAHME(meldung.größe == 0, "Vorgabe muss angenommen werden");
        }
        char quelle[1024];
        snprintf(quelle, sizeof(quelle), "%s%s%s", kopf, fälle[i].setzen, ende);
        SEM_t* sem = qs_modul_analysieren(&lokal, "pp/haupt.sss", quelle, true, NULL);
        TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), (char*)fälle[i].setzen);
        TEST_ANNAHME(qs_programmparameter_wert(sem, "L", "GELADEN") == fälle[i].erwartet, "Wert in der geladenen Datei");
        TEST_ANNAHME(qs_programmparameter_wert(sem, "N3", "TIEFE") == fälle[i].erwartet, "Wert in einer anderen Ausprägung");
        TEST_ANNAHME(qs_programmparameter_wert(sem, "A", "ART") == (fälle[i].erwartet == 7 ? 1 : 2),
            "Ein früher importiertes Modul muss den Wert schon kennen");
        TEST_ANNAHME(spf_programmparameter_vorgaben_prüfen(&lokal).größe == 0, "Die Datei gehört zum Programm");
    }

    // Ein Programmparameter macht keine eigene Ausprägung
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, qs_programmparameter_dateien, 5);
    SEM_t* sem = qs_modul_analysieren(&lokal, "pp/haupt.sss",
        "A || #import »m.sss«.\nB || #import »m.sss« { /TIEFE = 7; /STUFE = /Laut }.\nC || #import »m.sss« { /TIEFE = 7; /N = 2 }.\n"
        "Ausführen || () -> G32 { a | A/P = {}. b | B/P = a. ergo 0. }\n", true, NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), "Dasselbe Modul mit und ohne Argument");
    TEST_ANNAHME(qs_modul_symbol(sem, "A")->zone == qs_modul_symbol(sem, "B")->zone, "Nicht Teil des Schlüssels");
    TEST_ANNAHME(qs_modul_symbol(sem, "A")->zone != qs_modul_symbol(sem, "C")->zone, "#parameter trennt weiterhin");
    return prüfung_ergebnis_erfolg();
}

// Konstanten und `#wenn` laden ihre Module in Teilprogrammen (bedingt_vorrat.c). `gelesen`: wie oft die Datei dafür und
// für das Programm selbst gelesen wird; 0: so oft wie ohne Vorrat, also für jede Auswertung
Prüfung_Ergebnis
modul_prüfer_vorrat_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    static QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "mv/m.sss",
            .inhalt = "#import »unten.sss«.\n#umgebung stufe | G32 = 3.\nzähler | G32 = 10.\n"
                      "Weiter || () -> G32 { zähler += 1. Erhöhe(). ergo zähler + Stand(). }\n"
                      "Paar[T] || schablone { a | T. b | T. }\n"
                      "impl[T] Paar[T] { Zweites || (ego) -> T { ergo ego/b. } }\n"
                      "Gleich || (x | ?T) -> T { y | T = x. ergo y. }\n"
                      "Ton || variante { Hell. Dunkel. }\n",
        },
        {
            .pfad = "mv/unten.sss",
            .inhalt = "stand | G32 = 100.\nErhöhe || () { stand += 1. }\nStand || () -> G32 { ergo stand. }\n",
        },
        { .pfad = "mv/pp.sss", .inhalt = "#programmparameter (TIEFE | G32 = 2).\nTief || () -> G32 { ergo TIEFE. }\n" },
        { .pfad = "mv/e.sss", .inhalt = "#einfügen »Zahl || () -> G32 { ergo 5. }«.\n" },
        { .pfad = "mv/kreis.sss", .inhalt = "#import »haupt.sss«.\nK || () -> G32 { ergo 1. }\n" },
    };
    static const struct
    {
        const char* quelle;
        g32 datei;
        g32 gelesen;
        g64 werte[6]; // A bis F
    } fälle[] = {
        // Jede Auswertung beginnt mit den Anfangswerten der Module
        { "M || #import »m.sss«.\nA || M/Weiter().\nB || M/Weiter() + M/Weiter().\nC || M/Weiter().\n"
          "D || M/Weiter() + A.\nE || M/Weiter().\nF || M/Weiter().\n", 0, 3, { 112, 226, 112, 224, 112, 112 } },
        { "M || #import »m.sss«.\nA || M/Weiter().\nB || M/Weiter().\nC || M/Weiter().\n"
          "D || M/Weiter().\nE || M/Weiter().\nF || M/Weiter().\n", 1, 3, { 112, 112, 112, 112, 112, 112 } },
        // Ausprägungen mit gleichnamigen Typen aus verschiedenen Teilprogrammen
        { "M || #import »m.sss«.\nX || schablone { x | G32. }\nY || schablone { x | [3]G32. }\n"
          "Px || () -> G32 { p | M/Paar[X] = {}. p/b/x = 4. ergo p/Zweites()/x. }\n"
          "Py || () -> G32 { p | M/Paar[Y] = {}. p/b/x[2] = 6. ergo p/Zweites()/x[2]. }\n"
          "A || Px().\nB || Py().\nC || Px().\nD || M/Gleich(7).\nE || M/Gleich(N64(9)).\nF || Px() + Py().\n",
          0, 3, { 4, 6, 4, 7, 9, 10 } },
        // `#wenn`, auch abhängig in einer Ausprägung
        { "M || #import »m.sss«.\nT || M/Ton/Dunkel.\n#wenn M/Weiter() == 112 { A || 1. } sonst { A || 2. }\n"
          "#wenn T == M/Ton/Dunkel { B || 3. } sonst { B || 4. }\nW || (x | ?T) -> G32 {\n"
          "#wenn T == N64 { ergo M/Weiter(). } sonst { ergo 1. } }\n"
          "C || W(N64(1)).\nD || W(N8(1)).\nE || W(N64(1)).\nF || M/Weiter().\n", 0, 0, { 1, 3, 112, 1, 112, 112 } },
        // Was im Schöpfer Spuren hinterlässt, lädt jedes Teilprogramm selbst
        { "P || #import »pp.sss« { /TIEFE = 7 }.\nQ || #import »pp.sss«.\nA || Q/Tief().\nB || Q/Tief().\nC || Q/Tief().\n"
          "D || Q/Tief().\nE || P/Tief().\nF || Q/Tief().\n", 2, 0, { 7, 7, 7, 7, 7, 7 } },
        { "M || #import »e.sss«.\nA || M/Zahl().\nB || M/Zahl().\nC || M/Zahl().\nD || M/Zahl().\nE || M/Zahl().\nF || M/Zahl().\n",
          3, 0, { 5, 5, 5, 5, 5, 5 } },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        g32 anzahl = (g32)(sizeof(dateien) / sizeof(dateien[0]));
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, anzahl);
        for (g32 k = 0; k < anzahl; ++k)
        {
            dateien[k].lese_anzahl = 0;
        }
        SEM_t* sem = qs_modul_analysieren(&lokal, "mv/haupt.sss", fälle[i].quelle, false, NULL);
        for (g32 k = 0; k < bis_feld_anzahl(sem->diagnostik->meldungen); ++k)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, k);
            fprintf(stderr, "\n  unerwartete Meldung: %s\n", m->fehler != NULL ? m->fehler->text.daten : "?");
        }
        TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), (char*)fälle[i].quelle);
        for (g32 k = 0; k < 6; ++k)
        {
            char name[2] = { (char)('A' + k), '\0' };
            SEM_symbol_t* s = qs_modul_symbol(sem, name);
            TEST_ANNAHME(s != NULL && s->konst_ganz_wert == fälle[i].werte[k], (char*)fälle[i].quelle);
        }
        g32 gelesen = dateien[fälle[i].datei].lese_anzahl;
        TEST_ANNAHME(fälle[i].gelesen == 0 || gelesen == fälle[i].gelesen, "Der zweite Bedarf lädt für alle folgenden");
    }

    // Ein Kreis wird bei jeder Auswertung erkannt, auch wenn die Module schon einmal bereitstanden
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 5);
    SEM_t* sem = qs_modul_analysieren(&lokal, "mv/haupt.sss",
        "M || #import »kreis.sss«.\nA || M/K().\nB || M/K().\nC || M/K().\n", false, NULL);
    TEST_ANNAHME(spf_diagnostik_hat_fehler(*sem->diagnostik), "Zirkulärer Import");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_programmparameter_fehler_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    static const struct
    {
        const char* kopf;
        g32 kennung;
        const char* text; // steht in der Meldung
    } fälle[] = {
        { "S || #import »setzt.sss«.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "nur das Hauptprogramm" },
        { "S || #import »m.sss« { /TIEFE = 1 }.\nT || #import »m.sss« { /TIEFE = 2 }.",
          SPF_FEHLER_KENNUNG_MODULPARAMETER, "zwei verschiedene Werte" },
        { "A || #import »a.sss«.\nS || #import »m.sss« { /TIEFE = A/ART + 5 }.",
          SPF_FEHLER_KENNUNG_MODULPARAMETER, "Zyklus" },
        { "#lade »a.sss«\n#wenn ART == 2 { S || #import »m.sss« { /TIEFE = 7 }. }",
          SPF_FEHLER_KENNUNG_MODULPARAMETER, "Zyklus" },
        { "S || #import »m.sss« { /TIEFE = »x« }.", SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL, "" },
        { "S || #import »m.sss« { /TIFE = 1 }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "TIEFE" },
        { "#programmparameter (T | typ = G32).", SPF_FEHLER_KENNUNG_MODULPARAMETER, "" },
        { "#programmparameter (T | G32).", SPF_FEHLER_KENNUNG_MODULPARAMETER, "" },
        { "#programmparameter (T | G32 = 1).\n#programmparameter (U | G32 = 1).", SPF_FEHLER_KENNUNG_MODULPARAMETER, "" },
        { "#wenn wahr { #programmparameter (T | G32 = 1). }", SPF_FEHLER_KENNUNG_MODULPARAMETER, "" },
        { "#programmparameter (T | G32 = 1).\n#parameter (T | G32 = 1).",
          SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN, "" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, qs_programmparameter_dateien, 5);
        char quelle[512];
        snprintf(quelle, sizeof(quelle), "%s\nAusführen || () -> G32 { ergo 0. }\n", fälle[i].kopf);
        SEM_t* sem = qs_modul_analysieren(&lokal, "pp/haupt.sss", quelle, true, NULL);
        w32 gefunden = false;
        for (g32 k = 0; k < bis_feld_anzahl(sem->diagnostik->meldungen); ++k)
        {
            const SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, k);
            gefunden = gefunden || strstr(m->fehler->text.daten, fälle[i].text) != NULL;
        }
        TEST_ANNAHME(spf_diagnostik_hat_meldung(*sem->diagnostik, fälle[i].kennung) && gefunden, (char*)fälle[i].kopf);
    }

    static const struct
    {
        const char* datei;
        const char* name;
        const char* wert;
        const char* text;
    } vorgaben[] = {
        { "m.sss", "TIFE", "1", "es gibt: AN, TIEFE, STUFE" },
        { "m.sss", "N", "1", "es gibt: AN, TIEFE, STUFE" }, // #parameter setzt nur der Importeur
        { "a.sss", "X", "1", "deklariert kein #programmparameter" },
        { "m.sss", "AN", "", "kein Ausdruck" },
        { "m.sss", "AN", "wahr unwahr", "kein Ausdruck" },
    };
    for (g32 i = 0; i < (g32)(sizeof(vorgaben) / sizeof(vorgaben[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, qs_programmparameter_dateien, 5);
        SPF_diagnostik_t* diagnostik = spf_diagnostik(schöpfer->pspeicher);
        SPF_programmparameter_angabe_t angabe = {
            .datei = bis_text((char*)vorgaben[i].datei),
            .arbeitspfad = bis_text((char*)vorgaben[i].datei),
            .name = bis_text((char*)vorgaben[i].name),
            .wert = bis_text((char*)vorgaben[i].wert),
        };
        BIS_text_t meldung = spf_programmparameter_vorgeben(&lokal, bis_text("pp/haupt.sss"), &angabe, diagnostik);
        TEST_ANNAHME(meldung.größe > 0 && strstr(meldung.daten, vorgaben[i].text) != NULL, (char*)vorgaben[i].text);
    }

    // Vorgabe für eine Datei, die niemand einbindet
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, qs_programmparameter_dateien, 5);
    SPF_diagnostik_t* diagnostik = spf_diagnostik(schöpfer->pspeicher);
    SPF_programmparameter_angabe_t angabe = {
        .datei = bis_text("m.sss"), .arbeitspfad = bis_text("m.sss"), .name = bis_text("AN"), .wert = bis_text("wahr"),
    };
    spf_programmparameter_vorgeben(&lokal, bis_text("pp/haupt.sss"), &angabe, diagnostik);
    qs_modul_analysieren(&lokal, "pp/haupt.sss", "Ausführen || () -> G32 { ergo 0. }\n", true, NULL);
    TEST_ANNAHME(strstr(spf_programmparameter_vorgaben_prüfen(&lokal).daten, "gehört nicht zum Programm") != NULL,
        "Eine fremde Datei muss gemeldet werden");
    return prüfung_ergebnis_erfolg();
}

// Analysiert `kopf` samt Hauptmethode mit `rumpf` und zählt die Fehler (ohne Hinweise) der Kennung E0059
static SEM_t*
qs_lokal_analysieren(SPF_schöpfer_t* lokal, const char* kopf, const char* rumpf, g32* lokale, g32* fehler)
{
    char quelle[2048];
    snprintf(quelle, sizeof(quelle), "%s\nAusführen || () -> G32 { %s ergo 0. }\n", kopf, rumpf);
    SEM_t* sem = qs_modul_analysieren(lokal, "lk/haupt.sss", quelle, true, NULL);
    *lokale = 0;
    *fehler = 0;
    for (g32 k = 0; k < bis_feld_anzahl(sem->diagnostik->meldungen); ++k)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, k);
        w32 ist_fehler = m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER;
        *fehler += ist_fehler;
        *lokale += ist_fehler && m->fehler->kennung == SPF_FEHLER_KENNUNG_LOKALER_NAME;
    }
    return sem;
}

Prüfung_Ergebnis
modul_prüfer_lokaler_zugriff_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        { .pfad = "lk/k.sss", .inhalt = "T || schablone { x | G32. }\n" },
        {
            .pfad = "lk/m.sss",
            .inhalt = "K || #import »k.sss«.\n"
                      "#parameter (#lokal TIEFE | N64 = 2).\n"
                      "#lokal PUFFER || 4.\n"
                      "#lokal\n{\n"
                      "    Hilfs || schablone { x | G32. }\n"
                      "    V || vertrag { W || (*ego) -> G32. }\n"
                      "    g | G32 = 1.\n"
                      "    #wenn PUFFER == 4 { F || (n | G32) -> G32 { ergo n. } }\n"
                      "    D || fremd »c« { labs || (n | G32) -> G32. }\n"
                      "}\n"
                      "#lokal C || fremd »c« { abs || (n | G32) -> G32. }\n"
                      "Betrag || (n | G32) -> G32 { ergo C/abs(n) + D/labs(n). }\n"
                      "Offen || () -> G32 { h | Hilfs = { /x = 1 }. ergo F(h/x) + g + PUFFER + G32(TIEFE). }\n",
        },
        // Mit `#lade` verbundene Dateien sind ein Modul
        { .pfad = "lk/l.sss", .inhalt = "#lade »m.sss«\nAuch || () -> G32 { ergo F(PUFFER). }\n" },
        { .pfad = "lk/s.sss", .inhalt = "K || #import »k.sss«.\nA || typ = K/T.\n" },
    };
    static const char benannt[] = "M || #import »m.sss«.";
    static const char unbenannt[] = "#import »m.sss«.";
    static const struct
    {
        const char* kopf;
        const char* rumpf;
        g32 lokale;
    } fälle[] = {
        { benannt, "#ausgabe M/Offen()", 0 },
        { unbenannt, "#ausgabe Offen()", 0 },
        { "M || #import »m.sss« { /TIEFE = 5 }.", "#ausgabe M/Offen()", 0 },
        { "#lade »m.sss«", "h | Hilfs = {}. #ausgabe F(PUFFER) + g + h/x #ausgabe TIEFE k | K/T = {}.", 0 },
        { "L || #import »l.sss«.", "#ausgabe L/Auch()", 0 },
        { "#import »m.sss«.\nPUFFER || 1.\nF || () { }", "F(). #ausgabe PUFFER", 0 },
        { "S || #import »s.sss«.", "k | S/A = {}.", 0 },
        { benannt, "#ausgabe M/Betrag(-1)", 0 },
        { benannt, "#ausgabe M/C/abs(-1)", 1 },
        { unbenannt, "#ausgabe C/abs(-1)", 1 },
        { benannt, "#ausgabe M/PUFFER", 1 },
        { benannt, "#ausgabe M/TIEFE", 1 },
        { benannt, "#ausgabe M/F(1)", 1 },
        { benannt, "M/g = 2.", 1 },
        { benannt, "h | *M/Hilfs.", 1 },
        { benannt, "f | [M/PUFFER]G32.", 1 },
        { benannt, "k | *M/K/T.", 1 },
        { benannt, "mit M/{PUFFER}.", 1 },
        { "M || #import »m.sss«.\nD || M/PUFFER + 1.", "", 1 },
        { "M || #import »m.sss«.\n#wenn M/PUFFER == 4 { D || 1. }", "", 1 },
        { "M || #import »m.sss«.\nD || (x | ?T | M/V) { }", "", 1 },
        { "M || #import »m.sss«.\nP || #prägen M/F(n = 1).", "", 1 },
        { unbenannt, "#ausgabe PUFFER", 1 },
        { unbenannt, "#ausgabe F(1)", 1 },
        { unbenannt, "h | *Hilfs.", 1 },
        { "L || #import »l.sss«.", "#ausgabe L/PUFFER", 1 },
        { "S || #import »s.sss«.", "k | *S/K/T.", 1 },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 4);
        g32 lokale = 0;
        g32 fehler = 0;
        SEM_t* sem = qs_lokal_analysieren(&lokal, fälle[i].kopf, fälle[i].rumpf, &lokale, &fehler);
        TEST_ANNAHME_GL_G32(fälle[i].lokale, lokale, (char*)(fälle[i].rumpf[0] != 0 ? fälle[i].rumpf : fälle[i].kopf));
        TEST_ANNAHME(fälle[i].lokale > 0 || fehler == 0, (char*)fälle[i].rumpf);
        TEST_ANNAHME(!spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER),
            "Lokal ist nicht »unbekannt«");
    }

    // Die Meldung nennt die Deklaration im Modul
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 4);
    g32 lokale = 0;
    g32 fehler = 0;
    SEM_t* sem = qs_lokal_analysieren(&lokal, benannt, "#ausgabe M/PUFFER", &lokale, &fehler);
    w32 hinweis = false;
    for (g32 k = 0; k < bis_feld_anzahl(sem->diagnostik->meldungen); ++k)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, k);
        hinweis = hinweis || (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_HINWEIS
            && strstr(spf_stelle_datei(&m->spanne.von).daten, "m.sss") != NULL);
    }
    TEST_ANNAHME(hinweis, "Ein Hinweis zeigt auf die lokale Deklaration");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_lokale_typen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        { .pfad = "lk/k.sss", .inhalt = "Opt[T] || variante { Nichts. Etwas | T. }\nG || vertrag { Q || (*ego) -> G32. }\n" },
    };
    static const char kopf[] =
        "K || #import »k.sss«.\n"
        "#lokal L || schablone { x | G32. }\n"
        "#lokal A || variante { Eins. Zwei. }\n"
        "#lokal V || vertrag { W || (*ego) -> G32. }\n"
        "#lokal Zahl || typ = G32.\n"
        "#lokal Zeiger || typ = *L.\n"
        "#lokal H[T] || schablone { w | T. }\n"
        "W2[T] || schablone { w | T. }\n"
        "S || schablone { x | G32. }\n";
    static const struct
    {
        const char* text;
        g32 lokale;
    } fälle[] = {
        { "F || (x | L) { }", 1 },
        { "F || (x | []*L) { }", 1 },
        { "F || () -> (n | G32; m | L) { ergo 1; {}. }", 1 },
        { "F || (x | (L) -> G32) { }", 1 },
        { "F || (x | ?T | V) { }", 1 },
        { "F || (x | *dyn V) { }", 1 },
        { "F || (x | *Zeiger) { }", 1 },
        { "F || () -> K/Opt[L] { ergo /Nichts. }", 1 },
        { "D || schablone { p | *L. }", 1 },
        { "D[T | V] || schablone { p | T. }", 1 },
        { "D || vereinigung { n | N64. p | *L. }", 1 },
        { "D || variante { N. E | L. }", 1 },
        { "D || typ = L.", 1 },
        { "D || vertrag { M || (*ego; l | L). }", 1 },
        { "g | L = {}.", 1 },
        { "g | W2[L] = {}.", 1 },
        { "g | H[G32] = {}.", 1 },
        { "g || A/Eins.", 1 },
        { "a; b |= F().\n#lokal F || () -> (L; G32) { ergo {}; 1. }", 1 },
        { "impl S { M || (*ego; l | L) { } }", 1 },
        { "impl[T | V] K/G für W2[T] { Q || (*ego) -> G32 { ergo 1. } }", 1 },
        { "#parameter (P | A = /Eins).", 1 },
        // Erlaubt
        { "#lokal F || (x | L; y | ?T | V) -> *H[L] { ergo undefiniert. }", 0 },
        { "#parameter (#lokal P | A = /Eins).", 0 },
        { "F || (x | Zahl) -> K/Opt[Zahl] { l | L = { /x = x }. ergo /Etwas(l/x). }", 0 },
        { "D[L] || schablone { x | L. }", 0 }, // der eigene Typparameter
        { "impl L { M || (*ego; l | L) { } }\nimpl V für S { W || (*ego) -> G32 { ergo 1. } }", 0 },
        { "impl K/G für W2[L] { Q || (*ego) -> G32 { l | L = ego/w. ergo l/x. } }", 0 },
        // Falsche Stellen
        { "#lokal impl S { }", 1 },
        { "#lokal #lade »k.sss«", 1 },
        { "#lokal #umgebung f | G32 = 1.", 1 },
        { "#lokal #parameter (P | G32 = 1).", 1 },
        { "#lokal { #ausgabe 1 }", 1 },
        { "#marke x\n#lokal D || schablone { }", 1 },
        { "D || schablone { #lokal x | G32. }", 1 },
        { "impl S { #lokal M || () { } }", 1 },
        { "F || () { #lokal x | G32 = 1. }", 1 },
        { "#lokal F || (x | G32) { }\nF || (x | Text) { }", 1 },
        { "#lokal F || (x | G32) { }\n#lokal F || (x | Text) { }", 0 },
        { "#lokal #marke x\nD || schablone { }", 0 },
        { "#lokal { }", 0 },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 1);
        char quelle[1536];
        snprintf(quelle, sizeof(quelle), "%s%s", kopf, fälle[i].text);
        g32 lokale = 0;
        g32 fehler = 0;
        qs_lokal_analysieren(&lokal, quelle, "", &lokale, &fehler);
        TEST_ANNAHME_GL_G32(fälle[i].lokale, lokale, (char*)fälle[i].text);
        TEST_ANNAHME_GL_G32(fälle[i].lokale, fehler, (char*)fälle[i].text);
    }
    return prüfung_ergebnis_erfolg();
}

// Gleiche Namen aus mehreren Modulen sind Überladungen; was gewählt wird, prüft t/stdlib/überladung_module.sss
Prüfung_Ergebnis
modul_prüfer_überladung_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        { .pfad = "lk/a.sss", .inhalt = "P || schablone { x | G32. }\nF || (p | P) -> G32 { ergo 1. }\n" },
        { .pfad = "lk/b.sss", .inhalt = "#import »a.sss«.\nF || (x | G32) -> G32 { ergo 2. }\nK || 1.\n"
                                        "impl P { M || (*ego) -> G32 { ergo 1. } }\n" },
        { .pfad = "lk/c.sss", .inhalt = "#import »a.sss«.\nF || (n | G32) -> G32 { ergo 3. }\n"
                                        "impl P { M || (*ego) -> G32 { ergo 2. } M || (*ego; n | G32) -> G32 { ergo 3. } }\n" },
        { .pfad = "lk/d.sss", .inhalt = "K || (x | Text) -> G32 { ergo 4. }\nF || (x | ?T; y | T) -> G32 { ergo 5. }\n" },
        { .pfad = "lk/e.sss", .inhalt = "F || (u | ?U; v | U) -> G32 { ergo 6. }\n" },
        { .pfad = "lk/m.sss", .inhalt = "#parameter (E | typ = G32).\nF || (e | E; f | Text) -> G32 { ergo 7. }\n" },
    };
    static const struct
    {
        const char* kopf;
        const char* rumpf;
        g32 fehler;
    } fälle[] = {
        { "#import »a.sss«.\n#import »b.sss«.", "p | P = {}. #ausgabe F(p) + F(1)", 0 },
        { "#import »b.sss«.\n#import »a.sss«.\n#import »b.sss«.", "p | P = {}. #ausgabe F(p) + F(1)", 0 },
        { "#import »b.sss«.", "#ausgabe F(1)", 0 },
        // Was b.sss importiert, bringt es nicht mit
        { "#import »b.sss«.\nA || #import »a.sss«.", "p | A/P = {}. #ausgabe F(p)", 1 },
        // Dieselben Parameter bleiben ein Fehler, auch zwischen Vorlagen und mit einer eigenen Routine
        { "#import »b.sss«.\n#import »c.sss«.", "#ausgabe 1", 1 },
        { "#import »d.sss«.\n#import »e.sss«.", "#ausgabe 1", 1 },
        { "#import »b.sss«.\nF || (z | G32) -> G32 { ergo 8. }", "#ausgabe 1", 1 },
        // Eine Konstante und eine Routine sind keine Überladungen
        { "#import »b.sss«.\n#import »d.sss«.", "#ausgabe 1", 1 },
        { "#import »b.sss«.\nD || #import »d.sss«.", "#ausgabe D/K(»a«) + K", 0 },
        // Ein Import mit eigenem Typ kommt erst nach den eigenen Deklarationen
        { "#import »b.sss«.\nEigen || schablone { z | G32. }\nF || (e | Eigen) -> G32 { ergo 9. }\n"
          "#import »m.sss« { /E = Eigen }.", "e | Eigen = {}. #ausgabe F(e; »a«) + F(e) + F(1)", 0 },
        { "Eigen || schablone { z | G32. }\nF || (e | Eigen; t | Text) -> G32 { ergo 9. }\n"
          "#import »m.sss« { /E = Eigen }.", "#ausgabe 1", 1 },
        // Zwei Module, die einander nicht sehen, mit derselben Methode: erst der Aufruf ist mehrdeutig
        { "#import »a.sss«.\nB || #import »b.sss«.\nC || #import »c.sss«.", "p | P = {}. #ausgabe p/M(1)", 0 },
        { "#import »a.sss«.\nB || #import »b.sss«.\nC || #import »c.sss«.", "p | P = {}. #ausgabe p/M()", 1 },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 6);
        g32 lokale = 0;
        g32 fehler = 0;
        qs_lokal_analysieren(&lokal, fälle[i].kopf, fälle[i].rumpf, &lokale, &fehler);
        TEST_ANNAHME_GL_G32(fälle[i].fehler, fehler, (char*)fälle[i].kopf);
    }
    return prüfung_ergebnis_erfolg();
}

// Eine Zahl ohne Typ bekommt beim Schieben den ersten Typ, in den das Ergebnis passt; gibt es keinen, ist das ein Fehler
Prüfung_Ergebnis
modul_prüfer_schieben_ohne_typ_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    static const struct
    {
        const char* ausdruck;
        g32 fehler;
    } fälle[] = {
        { "Bit/SchiebeLinks(1; 31)", 0 },
        { "Bit/SchiebeLinks(1; 127)", 0 },
        { "Bit/SchiebeLinks(-1; 127)", 0 },
        { "Bit/SchiebeLinks(99999999999999999999; 60)", 0 },
        { "Bit/SchiebeRechts(1; 127)", 0 },
        { "Bit/SchiebeLinks(3; 127)", 1 },
        { "Bit/SchiebeLinks(-3; 126)", 1 },
        { "Bit/SchiebeLinks(Bit/SchiebeLinks(1; 100); 100)", 1 },
        { "Bit/SchiebeLinks(1; 128)", 1 },
        { "Bit/SchiebeLinks(1; -1)", 1 },
        { "Bit/SchiebeRechts(1; 128)", 1 },
        { "Bit/SchiebeLinks(3; G32(127))", 1 },
        // Mit Typ fallen Bits weg
        { "Bit/SchiebeLinks(N32(3); 31)", 0 },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, NULL, 0);
        lokal.bs = bis_bs();
        char rumpf[256];
        snprintf(rumpf, sizeof(rumpf), "x |= %s. #ausgabe x.", fälle[i].ausdruck);
        g32 lokale = 0;
        g32 fehler = 0;
        SEM_t* sem = qs_lokal_analysieren(&lokal, "Bit || #import »std/bit.sss«.", rumpf, &lokale, &fehler);
        TEST_ANNAHME_GL_G32(fälle[i].fehler, fehler, (char*)fälle[i].ausdruck);
        TEST_ANNAHME(spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT)
            == (fälle[i].fehler > 0), (char*)fälle[i].ausdruck);
    }
    return prüfung_ergebnis_erfolg();
}

// Ein Modul reicht nicht weiter, was es importiert, und die Vorgabe eines Vertrags gilt mit den Namen seines Moduls
Prüfung_Ergebnis
modul_prüfer_lokaler_import_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        { .pfad = "lk/p.sss", .inhalt = "P || schablone { x | G32. }\n"
                                        "Q || (p | P) -> G32 { ergo p/x. }\n"
                                        "Q || (n | G32) -> G32 { ergo n. }\n" },
        { .pfad = "lk/q.sss", .inhalt = "#import »p.sss«.\n"
                                        "R || () -> P { ergo { /x = 3 }. }\n"
                                        "S || (p | P) -> G32 { ergo Q(p) + Q(1). }\n" },
        { .pfad = "lk/r1.sss", .inhalt = "#import »p.sss«.\nP2 || typ = P.\nQ || (t | Text) -> G32 { ergo 10 + Q(1). }\n"
                                         "Q || (a | G32; b | G32) -> G32 { ergo a + b. }\nQ1 || () -> G32 { ergo Q(2). }\n" },
        { .pfad = "lk/r2.sss", .inhalt = "Pm || #import »p.sss«.\nR2 || () -> Pm/P { ergo { /x = 4 }. }\n" },
        { .pfad = "lk/v.sss", .inhalt = "#lokal HILF || 3.\n"
                                        "#lokal Hf || (n | G32) -> G32 { ergo n. }\n"
                                        "V || vertrag { A || (*ego) -> G32. B || (*ego) -> G32 { ergo Hf(HILF) + ego/A(). } }\n"
                                        "VG[R] || vertrag { C || (*ego; r | R) -> R { ergo r. } D || (*ego) -> G32 { ergo Hf(HILF). } }\n" },
        { .pfad = "lk/w.sss", .inhalt = "MITTE || 4.\n"
                                        "Wiegbar || vertrag { Gewicht || (*ego) -> N64. }\n"
                                        "impl G32 { Doppelt || (*ego) -> N64 { ergo N64(*ego * 2). } }\n"
                                        "impl Wiegbar für N8 { Gewicht || (*ego) -> N64 { ergo 5. } }\n"
                                        "Punkt || schablone { x | N64. }\n"
                                        "impl Punkt { Neu || (x | N64) -> Punkt { ergo { /x = x }. } }\n" },
        { .pfad = "lk/kaputt.sss", .inhalt = "Kaputt || schablone { x | FehltHier. }\n"
                                             "impl N8 { Gewicht || (*ego) -> N64 { ergo 5. } }\n" },
        { .pfad = "lk/n.sss", .inhalt = "VIER || 4.\n" },
    };
    static const struct
    {
        const char* kopf;
        const char* rumpf;
        g32 lokale;
    } fälle[] = {
        { "#import »q.sss«.", "#ausgabe S(R())", 0 },
        { "#import »q.sss«.\n#import »p.sss«.", "p | P = R(). #ausgabe Q(p) + S(p)", 0 },
        { "#import »p.sss«.\n#import »q.sss«.", "p | P = R(). #ausgabe Q(p) + S(p)", 0 },
        { "#import »q.sss«.\nP || 3.\nQ || () -> G32 { ergo 1. }", "#ausgabe P + Q()", 0 },
        // Ein Alias ist ein eigener Name des Moduls
        { "#import »r1.sss«.", "p | P2 = { /x = 1 }. #ausgabe p/x", 0 },
        { "#import »r1.sss«.", "p | P.", 1 },
        // Eigene Überladungen eines importierten Namens sieht der Importeur, die importierten nicht
        { "#import »r1.sss«.", "#ausgabe Q(»a«) + Q(1; 2) + Q1()", 0 },
        { "M || #import »r1.sss«.", "#ausgabe M/Q(»a«) + M/Q(1; 2)", 0 },
        { "M || #import »r1.sss«.\nmit M.", "#ausgabe Q(»a«) + Q(1; 2)", 0 },
        // Auch ein Import mit Namen gehört nur dem Modul
        { "#import »r2.sss«.", "p |= R2(). #ausgabe p/x", 0 },
        { "#import »r2.sss«.", "p | Pm/P.", 1 },
        { "#import »r2.sss«.", "#ausgabe Pm/Q(1)", 1 },
        { "M || #import »r2.sss«.", "p | M/Pm/P.", 1 },
        { "M || #import »r2.sss«.", "#ausgabe M/Pm/Q(1)", 1 },
        { "#import »r2.sss«.\nPm || 3.", "#ausgabe Pm", 0 },
        // `#lokal` vor einem Import ist überflüssig und ein Fehler
        { "#lokal #import »p.sss«.", "#ausgabe Q(1)", 1 },
        { "#lokal M || #import »p.sss«.", "#ausgabe M/Q(1)", 1 },
        { "#lokal { #import »p.sss«. X || 1. }", "#ausgabe Q(X)", 1 },
        // Was ein Modul für sich behält, bringt es nicht mit: das #lade zählt
        { "#import »q.sss«.\n#lade »p.sss«", "p | P = {}. #ausgabe Q(p)", 0 },
        { "#import »q.sss«.", "p | *P.", 1 },
        { "#import »q.sss«.", "#ausgabe Q(1)", 1 },
        { "M || #import »q.sss«.", "#ausgabe M/Q(1)", 1 },
        { "#import »v.sss«.\nHf || 7.\nT || schablone { }\nimpl V für T { A || (*ego) -> G32 { ergo 1. } }\nimpl VG[G32] für T { }",
          "t | T. #ausgabe t/B() + t/C(1) + t/D()", 0 },
        { "M || #import »v.sss«.\nT[X] || schablone { x | X. }\nimpl[X] M/V für T[X] { A || (*ego) -> G32 { ergo 1. } }",
          "t | T[N8] = {}. #ausgabe t/B()", 0 },
        // Konstanten binden ein `#import` ohne Namen nur ein, wenn sie etwas daraus brauchen
        { "#import »w.sss«.\nArt || variante(N8) { A. B. }\nN || N64(Art/B) + 1.", "f | [N]G32. annahme(f/länge == 2).", 0 },
        { "#import »w.sss«.\nN || MITTE + 1.\nK || N * 2.", "f | [K]G32. annahme(f/länge == 10).", 0 },
        { "#import »w.sss«.\nA || G32(3).\nN || #! A/Doppelt().", "f | [N]G32. annahme(f/länge == 6).", 0 },
        { "#import »w.sss«.\nA || N8(3).\nN || #! A/Gewicht().", "f | [N]G32. annahme(f/länge == 5).", 0 },
        { "#import »w.sss«.\nHole || () -> N64 { p | Punkt = { /x = 7 }. ergo p/x. }\nN || #! Hole().",
          "f | [N]G32. annahme(f/länge == 7).", 0 },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(
            schöpfer->pspeicher, dateien, (g32)(sizeof(dateien) / sizeof(dateien[0])));
        g32 lokale = 0;
        g32 fehler = 0;
        qs_lokal_analysieren(&lokal, fälle[i].kopf, fälle[i].rumpf, &lokale, &fehler);
        TEST_ANNAHME_GL_G32(fälle[i].lokale, lokale, (char*)fälle[i].kopf);
        TEST_ANNAHME(fälle[i].lokale > 0 || fehler == 0, (char*)fälle[i].kopf);
    }

    // Ein kaputtes Modul ohne Namen zeigt, ob eine Konstante es mitübersetzt: dann lässt auch sie sich nicht auswerten
    static const struct
    {
        const char* konstanten;
        w32 übersetzt_mit;
    } mitgenommen[] = {
        { "M || #import »n.sss«.\nN || M/VIER + 1.", false },
        { "Bit || #import »std/bit.sss«.\nN || Bit/SchiebeLinks(N64(1); 3).", false },
        { "Bit || #import »std/bit.sss«.\nA || 2.\nN || Bit/SchiebeRechts(Bit/SchiebeLinks(A; 3); 1) + 1.", false },
        { "A || N8(3).\nN || #! A/Gewicht().", true },
        { "Bit || #import »std/bit.sss«.\nA || N8(3).\nN || Bit/SchiebeLinks(A/Gewicht(); 3).", true },
    };
    for (g32 i = 0; i < (g32)(sizeof(mitgenommen) / sizeof(mitgenommen[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(
            schöpfer->pspeicher, dateien, (g32)(sizeof(dateien) / sizeof(dateien[0])));
        lokal.bs.DateiEinlesen = qs_vfs_oder_datei_einlesen;
        char kopf[512];
        snprintf(kopf, sizeof(kopf), "#import »kaputt.sss«.\n%s", mitgenommen[i].konstanten);
        g32 lokale = 0;
        g32 fehler = 0;
        SEM_t* sem = qs_lokal_analysieren(&lokal, kopf, "#ausgabe N.", &lokale, &fehler);
        // Sonst nur der unbekannte Datentyp im kaputten Modul selbst
        TEST_ANNAHME_GL_G32(mitgenommen[i].übersetzt_mit ? 2 : 1, fehler, (char*)mitgenommen[i].konstanten);
        TEST_ANNAHME(spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_BEDINGT_FEHLER)
            == mitgenommen[i].übersetzt_mit, (char*)mitgenommen[i].konstanten);
    }

    // Ein Programm importiert die Bibliothek; `#lade` ist nur eine Warnung
    static const char* const geladen[] = { "#lade \"std/zufall.sss\"", "#import \"std/zufall.sss\"." };
    for (g32 i = 0; i < 2; ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        SPF_schöpfer_t lokal = spf_schöpfer(&sp, &sp, bis_bs());
        SPF_lexer_t* lexer = spf_lexer(&sp, bis_text("lk/haupt.sss"), bis_text((char*)geladen[i]));
        SPF_syntax_t* syntax = spf_syntax(&lokal, bis_text("lk/haupt.sss"), spf_lexer_starten(&lokal, lexer, 0));
        spf_syn_starten(syntax, 0);
        TEST_ANNAHME(spf_diagnostik_hat_meldung(syntax->diagnostik, SPF_FEHLER_KENNUNG_BIBLIOTHEK_GELADEN) == (i == 0),
            "Warnung vor #lade der Standardbibliothek");
        TEST_ANNAHME(!spf_diagnostik_hat_abbruchgrund(syntax->diagnostik), "Eine Warnung ist kein Fehler");
        bis_speicher_arena_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}
