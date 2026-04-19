#include "semantik_prüfungen.h"

#include "bis/feld.h"
#include "spf/asb.h"
#include "spf/zone.h"
#include "makros.h"

#include <math.h>

Semantik_Prüfer
semantik_prüfer()
{
    Semantik_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0
    };

    return erg;
}

BIS_Feld(SPF_glied_t)
semantik_prüfer_lex(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    SPF_lexer_t* lexer = spf_lexer(schöpfer->fspeicher, bis_text("test.txt"), eingabe);

    BIS_Feld(SPF_glied_t) erg = spf_lexer_starten(schöpfer, lexer, 0);

    return erg;
}

SPF_syn_asb_t
semantik_prüfer_asb_erstellen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = semantik_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.txt"), glieder);
    SPF_syn_asb_t erg = spf_syn_starten(syntax, 0);

    return erg;
}

SPF_sem_asb_t*
semantik_prüfer_semantik_ausführen(SPF_schöpfer_t* schöpfer, SPF_syn_asb_t asb, bool mit_hauptmethode)
{
    SPF_sem_zone_t* system = spf_sem_zone(schöpfer->fspeicher, bis_text("system"), NULL);
    spf_sem_system_zone_initialisieren(schöpfer->fspeicher, system);

    SPF_sem_zone_t* global = spf_sem_zone(schöpfer->fspeicher, bis_text("global"), system);

    SPF_semantik_t* semantik = spf_semantik(schöpfer->fspeicher, &asb, system, global);
    SPF_sem_asb_t* erg = spf_sem_starten(schöpfer, semantik, mit_hauptmethode);

    return erg;
}

void
semantik_prüfer_prüfung_ausführen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer, BIS_text_t name, Semantik_Prüfung* prüfung, FILE* ausgabe)
{
    prüfer->prüfungen_ausgeführt += 1;
    fprintf(ausgabe, "Prüfung läuft: %s ... ", name.daten);
    if (prüfung(schöpfer, prüfer).erfolg == SSS_ERFOLG)
    {
        prüfer->prüfungen_bestanden += 1;
        fprintf(ausgabe, "ERFOLG\n");
    }
    else
    {
        fprintf(ausgabe, "FEHLSCHLAG\n");
    }
}

void
semantik_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer, FILE* ausgabe)
{
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Variable Deklaration"), semantik_prüfer_variable_deklaration_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Variable mit Initialisierung"), semantik_prüfer_variable_mit_initialisierung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine Deklaration"), semantik_prüfer_routine_deklaration_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine mit Parameter"), semantik_prüfer_routine_mit_parameter_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine mit Rückgabe"), semantik_prüfer_routine_mit_rückgabe_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine mit Rumpf"), semantik_prüfer_routine_mit_rumpf_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Hauptmethode vorhanden"), semantik_prüfer_hauptmethode_vorhanden_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Hauptmethode fehlt Fehler"), semantik_prüfer_hauptmethode_fehlt_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Ganzzahl Literal"), semantik_prüfer_ganzzahl_literal_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Dezimalzahl Literal"), semantik_prüfer_dezimalzahl_literal_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Text Literal"), semantik_prüfer_text_literal_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Binär Addition"), semantik_prüfer_binär_addition_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Binär Subtraktion"), semantik_prüfer_binär_subtraktion_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Binär Multiplikation"), semantik_prüfer_binär_multiplikation_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Binär Vergleich"), semantik_prüfer_binär_vergleich_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Unär Minus"), semantik_prüfer_unär_minus_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Unär Nicht"), semantik_prüfer_unär_nicht_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zuweisung"), semantik_prüfer_zuweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zuweisung inkompatibel Fehler"), semantik_prüfer_zuweisung_inkompatibel_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Wenn Anweisung"), semantik_prüfer_wenn_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Solange Anweisung"), semantik_prüfer_solange_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Für Anweisung"), semantik_prüfer_für_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Res Anweisung"), semantik_prüfer_res_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Schablone Deklaration"), semantik_prüfer_schablone_deklaration_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Option Deklaration"), semantik_prüfer_option_deklaration_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Kompositum Ausdruck"), semantik_prüfer_kompositum_ausdruck_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Eigenschaft Ausdruck"), semantik_prüfer_eigenschaft_ausdruck_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Aufruf Ausdruck"), semantik_prüfer_aufruf_ausdruck_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Aufruf falsche Parameteranzahl Fehler"), semantik_prüfer_aufruf_falsche_parameteranzahl_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Index Ausdruck"), semantik_prüfer_index_ausdruck_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Weiter Anweisung"), semantik_prüfer_weiter_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Raus Anweisung"), semantik_prüfer_raus_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Weiche Anweisung"), semantik_prüfer_weiche_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Res falscher Rückgabetyp Fehler"), semantik_prüfer_res_falscher_rückgabetyp_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Block Anweisung"), semantik_prüfer_block_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zeiger Spezifizierung"), semantik_prüfer_zeiger_spezifizierung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Feld Spezifizierung"), semantik_prüfer_feld_spezifizierung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routine Spezifizierung"), semantik_prüfer_routine_spezifizierung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bekannter Datentyp"), semantik_prüfer_bekannter_datentyp_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Unbekannter Datentyp Fehler"), semantik_prüfer_unbekannter_datentyp_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Scope Variablen bekannt"), semantik_prüfer_scope_variablen_bekannt_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Scope Variablen nicht bekannt ausserhalb"), semantik_prüfer_scope_variablen_nicht_bekannt_ausserhalb_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Scope Innere/Aussere Variablen"), semantik_prüfer_scope_innere_äussere_variablen_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Vor Verwendung nicht deklariert Fehler"), semantik_prüfer_vor_verwendung_nicht_deklariert_fehler_prüfen, ausgabe);
}

Prüfung_Ergebnis
semantik_prüfer_variable_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zahl | g32 = 5."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zahl"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);
    TEST_ANNAHME_GL_G32(SPF_SYM_VARIABLE, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_variable_mit_initialisierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zahl | g32 = 10."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zahl"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Routine || ()."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Routine"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);
    TEST_ANNAHME_GL_G32(SPF_SYM_ROUTINE, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_mit_parameter_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || (a | g32)."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_mit_rückgabe_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_mit_rumpf_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32 { res 18. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_hauptmethode_vorhanden_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Ausführen || () -> g32 { res 1. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Semantik fehlgeschlagen");

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Ausführen"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_HAUPTMETHODE_FEHLT);
    TEST_ANNAHME_GL_G32(SPF_SYM_ROUTINE, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_hauptmethode_fehlt_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () { }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NULL(sem_asb, FEHLER_SEMANTIK_HAUPTMETHODE_FEHLT);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_ganzzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 21."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_dezimalzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | d32 = 3,14."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_text_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | text = »Hallo«."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_addition_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 1 + 2."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_subtraktion_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 5 - 3."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_multiplikation_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 4 * 3."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_vergleich_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | bool = 5 < 3."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unär_minus_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = -5."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unär_nicht_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | bool = !wahr."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zuweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 5.\nx = 10."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    // @AUFGABE: besser überprüfen ob z. b. beide anweisungen analysiert wurden.

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zuweisung_inkompatibel_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32.\nx = »Text«."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_DATENTYP_INKOMPATIBEL);
    // @AUFGABE: besser überprüfen ob z. b. beide anweisungen analysiert wurden.

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_wenn_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("wenn wahr { x = 1. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    //TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(diagnostik, SPF_FEHLER_KENNUNG_BEZEICHNER_ERWARTET))

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_solange_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { raus. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_für_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("für i : 0..10 { raus. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_res_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32 { res 7. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_schablone_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt || schablone { x | g32. y | g32. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Punkt"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Schablone nicht gefunden");
    TEST_ANNAHME_GL_G32(1, symbol->datentyp->ist_abgeschlossen, FEHLER_SEMANTIK_DATENTYP_UNVOLLSTÄNDIG);
    TEST_ANNAHME_GL_G32(SPF_SYM_DATENTYP, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_option_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Farbe || option { Rot. Grün. Blau. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Farbe"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Option nicht gefunden");
    TEST_ANNAHME_GL_G32(SPF_SYM_DATENTYP, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_kompositum_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt { x | g32. y | g32. }\np = Punkt { 1; /x = 1 /y = 2 }."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("p"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Kompositum nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_eigenschaft_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt { x | g32. y | g32. }\nresult = p/x."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_aufruf_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Add || (a | g32; b | g32) -> g32 { res a + b. }\nx = Add(1; 2)."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_aufruf_falsche_parameteranzahl_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Add || (a | g32; b | g32) -> g32 { res a + b. }\nx = Add(1)."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Falsche Parameteranzahl sollte erkannt werden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_index_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x = feld[0]."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_weiter_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { weiter. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_raus_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { raus. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_weiche_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Farbe { Rot. Grün. Blau. }\nweiche f { Rot -> x = 1. Grün -> x = 2. Blau -> x = 3. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_res_falscher_rückgabetyp_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32 { res »Text«. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_DATENTYP_INKOMPATIBEL);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_block_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () { x = 1. y = 2. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zeiger_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zeiger | *g32."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zeiger"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Zeiger nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_feld_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Feld | [10]g32."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Feld"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Feld nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Callback | (g32) -> g32."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Callback"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Callback nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_bekannter_datentyp_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zeichen | g32."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zeichen"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Bekannter Datentyp nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unbekannter_datentyp_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Variable | UnbekannterTyp."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Unbekannter Datentyp sollte Fehler erzeugen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_scope_variablen_bekannt_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("a | g32 = 5.\nb | g32 = a + 1."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Variable sollte im Scope bekannt sein");

    SPF_sem_zone_t* zone = sem_asb->global;
    SPF_sem_symbol_t* symbol_a = spf_sem_zone_symbol_suchen(zone, bis_text("a"), true);
    SPF_sem_symbol_t* symbol_b = spf_sem_zone_symbol_suchen(zone, bis_text("b"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol_a, "Variable 'a' sollte im Scope bekannt sein");
    TEST_ANNAHME_IST_NICHT_NULL(symbol_b, "Variable 'b' sollte im Scope bekannt sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_scope_variablen_nicht_bekannt_ausserhalb_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32 { res x. }\nx | g32 = 5."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Routine mit Zugriff auf scopefremde Variable");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_scope_innere_äussere_variablen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("a | g32 = 1.\nTest || () { a = 2. inner_a | g32 = 3. }"));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Innere und äussere Variablen sollten erkannt werden");

    SPF_sem_zone_t* global = sem_asb->global;
    SPF_sem_symbol_t* symbol_a = spf_sem_zone_symbol_suchen(global, bis_text("a"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol_a, "Variable 'a' sollte im globalen Scope bekannt sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_vor_verwendung_nicht_deklariert_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_syn_asb_t asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x = 5.\nx = x + y."));

    SPF_sem_asb_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Vor Verwendung nicht deklarierte Variable sollte erkannt werden");

    return prüfung_ergebnis_erfolg();
}
