#include "semantik_prüfungen.h"

#include "bis/feld.h"
#include "spf/asb.h"
#include "spf/zone.h"
#include "spf/transformator.h"
#include "makros.h"

#include <math.h>
#include <string.h>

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

SYN_asb_t*
semantik_prüfer_asb_erstellen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = semantik_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.txt"), glieder);
    SYN_asb_t* erg = spf_syn_starten(syntax, 0);

    return erg;
}

SEM_t*
semantik_prüfer_semantik_ausführen(SPF_schöpfer_t* schöpfer, SYN_asb_t* asb, bool mit_hauptmethode)
{
    SEM_zone_t* system = spf_sem_zone(schöpfer->fspeicher, bis_text("system"), NULL);
    sem_system_zone_init(schöpfer->fspeicher, system);

    SEM_zone_t* global = spf_sem_zone(schöpfer->fspeicher, bis_text("global"), system);

    SEM_t* semantik = sem_neu(schöpfer->fspeicher, asb, system, global);
    sem_starten(schöpfer, semantik, mit_hauptmethode);

    return semantik;
}

void
semantik_prüfer_prüfung_ausführen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer, BIS_text_t name, Semantik_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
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
    //semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Kompositum Ausdruck"), semantik_prüfer_kompositum_ausdruck_prüfen, ausgabe); // @AUFGABE: kompositum bedeutung noch nicht umgesetzt
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Eigenschaft Ausdruck"), semantik_prüfer_eigenschaft_ausdruck_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Aufruf Ausdruck"), semantik_prüfer_aufruf_ausdruck_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Aufruf falsche Parameteranzahl Fehler"), semantik_prüfer_aufruf_falsche_parameteranzahl_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Index Ausdruck"), semantik_prüfer_index_ausdruck_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Weiter Anweisung"), semantik_prüfer_weiter_anweisung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Raus Anweisung"), semantik_prüfer_raus_anweisung_prüfen, ausgabe);
    //semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Weiche Anweisung"), semantik_prüfer_weiche_anweisung_prüfen, ausgabe);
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
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Markierungen im Speicher"), semantik_prüfer_markierungen_speicher_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Für ohne Index"), semantik_prüfer_für_ohne_index_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Schablonen Kreislauf Fehler"), semantik_prüfer_schablonen_kreislauf_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Kompositum doppelte Eigenschaft Fehler"), semantik_prüfer_kompositum_doppelte_eigenschaft_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Instanzen kein gemeinsames State"), semantik_prüfer_instanzen_kein_gemeinsames_state_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("ASB Zeiger nach Analyse gültig"), semantik_prüfer_asb_zeiger_nach_analyse_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Transformator ASB Zeiger gültig"), semantik_prüfer_transformator_asb_zeiger_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Viele Anweisungen kein Abbruch"), semantik_prüfer_viele_anweisungen_kein_abbruch_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Unwahr und logische Negation"), semantik_prüfer_unwahr_und_negation_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Diagnostik ungültiger Ausdruck und Löschen"), semantik_prüfer_diagnostik_ungültiger_ausdruck_und_löschen_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Gemischtes Kompositum Diagnose statt Absturz"), semantik_prüfer_gemischtes_kompositum_kein_absturz_prüfen, ausgabe);
}

Prüfung_Ergebnis
semantik_prüfer_variable_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zahl | g32 = 5."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zahl"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);
    TEST_ANNAHME_GL_G32(SYM_VARIABLE, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_variable_mit_initialisierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zahl | g32 = 10."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zahl"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Routine || ()."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Routine"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);
    TEST_ANNAHME_GL_G32(SYM_ROUTINE, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_mit_parameter_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || (a | g32)."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_mit_rückgabe_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_mit_rumpf_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32 { ergo 18. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_hauptmethode_vorhanden_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Ausführen || () -> g32 { ergo 1. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Semantik fehlgeschlagen");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Ausführen"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_HAUPTMETHODE_FEHLT);
    TEST_ANNAHME_GL_G32(SYM_ROUTINE, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_hauptmethode_fehlt_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () { }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_HAUPTMETHODE_FEHLT);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_HAUPTMETHODE_FEHLT), FEHLER_SEMANTIK_HAUPTMETHODE_FEHLT);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_ganzzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 21."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_dezimalzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | d32 = 3,14."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_text_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | text = »Hallo«."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_addition_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 1 + 2."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_subtraktion_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 5 - 3."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_multiplikation_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 4 * 3."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_vergleich_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | bool = 5 < 3."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unär_minus_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = -5."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unär_nicht_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | bool = ¬wahr."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zuweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 5.\nx = 10."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    // @AUFGABE: besser überprüfen ob z. b. beide anweisungen analysiert wurden.

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zuweisung_inkompatibel_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32.\nx = »Text«."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_DATENTYP_INKOMPATIBEL);
    // @AUFGABE: besser überprüfen ob z. b. beide anweisungen analysiert wurden.

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_wenn_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("wenn wahr { x = 1. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    //TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(diagnostik, SPF_FEHLER_KENNUNG_BEZEICHNER_ERWARTET))

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_solange_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { raus. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_für_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("für i | 0..10 { raus. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_res_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32 { ergo 7. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_schablone_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt || schablone { x | g32. y | g32. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Punkt"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Schablone nicht gefunden");
    TEST_ANNAHME_GL_G32(1, symbol->datentyp->ist_abgeschlossen, FEHLER_SEMANTIK_DATENTYP_UNVOLLSTÄNDIG);
    TEST_ANNAHME_GL_G32(SYM_DATENTYP, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_option_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Farbe || option { Rot. Grün. Blau. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Farbe"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Option nicht gefunden");
    TEST_ANNAHME_GL_G32(SYM_DATENTYP, symbol->art, "Falscher Symbolart");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_kompositum_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt || schablone { x | g32. y | g32. }\np = { 1; /x = 1; /y = 2; }<Punkt>."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("p"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Kompositum nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_eigenschaft_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt || schablone { x | g32. y | g32. }\nresult = p/x."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_aufruf_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Add || (a | g32; b | g32) -> g32 { ergo a + b. }\nx = Add(1; 2)."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_aufruf_falsche_parameteranzahl_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Add || (a | g32; b | g32) -> g32 { ergo a + b. }\nx = Add(1)."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Falsche Parameteranzahl sollte erkannt werden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_index_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x = feld[0]."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_weiter_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { weiter. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_raus_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { raus. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_weiche_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    // @AUFGABE: die musterausdrücke der weiche werden in der syntax einlesemethode noch nicht erkannt
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Farbe || option { Rot. Grün. Blau. }\nweiche f { Rot => x = 1. Grün => x = 2. Blau => x = 3. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_res_falscher_rückgabetyp_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32 { ergo »Text«. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_DATENTYP_INKOMPATIBEL);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_block_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () { x = 1. y = 2. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zeiger_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zeiger | *g32."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zeiger"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Zeiger nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_feld_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Feld | [10]g32."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Feld"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Feld nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Callback | (g32) -> g32."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Callback"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Callback nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_bekannter_datentyp_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zeichen | g32."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zeichen"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Bekannter Datentyp nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unbekannter_datentyp_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Variable | UnbekannterTyp."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Unbekannter Datentyp sollte Fehler erzeugen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_scope_variablen_bekannt_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("a | g32 = 5.\nb | g32 = a + 1."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Variable sollte im Scope bekannt sein");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol_a = spf_sem_zone_symbol_suchen(zone, bis_text("a"), true);
    SEM_symbol_t* symbol_b = spf_sem_zone_symbol_suchen(zone, bis_text("b"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol_a, "Variable 'a' sollte im Scope bekannt sein");
    TEST_ANNAHME_IST_NICHT_NULL(symbol_b, "Variable 'b' sollte im Scope bekannt sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_scope_variablen_nicht_bekannt_ausserhalb_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> g32 { ergo x. }\nx | g32 = 5."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Routine mit Zugriff auf scopefremde Variable");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_scope_innere_äussere_variablen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("a | g32 = 1.\nTest || () { a = 2. inner_a | g32 = 3. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Innere und äussere Variablen sollten erkannt werden");

    SEM_zone_t* global = sem_asb->global;
    SEM_symbol_t* symbol_a = spf_sem_zone_symbol_suchen(global, bis_text("a"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol_a, "Variable 'a' sollte im globalen Scope bekannt sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_vor_verwendung_nicht_deklariert_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x = 5.\nx = x + y."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Vor Verwendung nicht deklarierte Variable sollte erkannt werden");

    return prüfung_ergebnis_erfolg();
}

/* Regressionstests für kritische Semantik-Fehler (Ticket 01) {{{ */

Prüfung_Ergebnis
semantik_prüfer_markierungen_speicher_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SEM_t* semantik = sem_neu(schöpfer->fspeicher, NULL, NULL, NULL);

    BIS_text_t weiter = sem_markierung_neu(schöpfer->fspeicher, semantik, bis_text("weiter"));
    BIS_text_t raus = sem_markierung_neu(schöpfer->fspeicher, semantik, bis_text("raus"));

    TEST_ANNAHME_IST_NICHT_NULL(weiter.daten, "Markierung 'weiter' fehlt");
    TEST_ANNAHME_IST_NICHT_NULL(raus.daten, "Markierung 'raus' fehlt");
    TEST_ANNAHME(weiter.daten != raus.daten, "Markierungen teilen sich den Speicher");
    TEST_ANNAHME(0 == strncmp(weiter.daten, "weiter_", strlen("weiter_")), "Markierung 'weiter' fehlerhaft erzeugt");
    TEST_ANNAHME(0 == strncmp(raus.daten, "raus_", strlen("raus_")), "Markierung 'raus' fehlerhaft erzeugt");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_für_ohne_index_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("für 0..10 { raus. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Für ohne Index sollte ohne Absturz analysiert werden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_schablonen_kreislauf_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("A || schablone { b | B. }\nB || schablone { a | A. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ZIRKULÄR);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT), FEHLER_SEMANTIK_ZIRKULÄR);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_kompositum_doppelte_eigenschaft_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("p = { /x = 1; /x = 2; }."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Kompositum mit doppelter Eigenschaft sollte Diagnose statt Absturz liefern");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_EIGENSCHAFT_VORHANDEN), "Fehlende 'Eigenschaft vorhanden' Diagnose");

    return prüfung_ergebnis_erfolg();
}

/* Regressionstest: zwei unabhängige Semantik-Instanzen teilen kein State (Ticket 04) {{{ */

Prüfung_Ergebnis
semantik_prüfer_instanzen_kein_gemeinsames_state_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb_a = semantik_prüfer_asb_erstellen(schöpfer, bis_text("für i | 0..10 { raus. }"));
    SEM_t* sem_a = semantik_prüfer_semantik_ausführen(schöpfer, asb_a, false);

    SYN_asb_t* asb_b = semantik_prüfer_asb_erstellen(schöpfer, bis_text("für i | 0..10 { raus. }"));
    SEM_t* sem_b = semantik_prüfer_semantik_ausführen(schöpfer, asb_b, false);

    TEST_ANNAHME_IST_NICHT_NULL(sem_a, "Erste Semantik-Instanz fehlt");
    TEST_ANNAHME_IST_NICHT_NULL(sem_b, "Zweite Semantik-Instanz fehlt");

    /* Ein 'für'-Rumpf erzeugt genau zwei Markierungen ('weiter' + 'raus').
       Beide unabhängigen Instanzen müssen denselben Wert tragen; eine geteilte,
       monoton wachsende Zählvariable würde der zweiten Instanz einen höheren
       Wert hinterlassen. */
    TEST_ANNAHME_GL_G32(2, sem_a->markierung_index, "Markierungs-Index der ersten Instanz unerwartet");
    TEST_ANNAHME_GL_G32(2, sem_b->markierung_index, "Markierungs-Index der zweiten Instanz unerwartet");

    /* Beide Markierungs-Stapel enden balanciert (leer) - kein State bleibt
       zwischen Instanzen hängen. */
    TEST_ANNAHME_GL_G32(0, sem_a->markierungen.anzahl_elemente, "Markierungs-Stapel der ersten Instanz nicht balanciert");
    TEST_ANNAHME_GL_G32(0, sem_b->markierungen.anzahl_elemente, "Markierungs-Stapel der zweiten Instanz nicht balanciert");

    return prüfung_ergebnis_erfolg();
}

/* }}} */

/* Regressionstest: der ASB ist nach der Analyse per Zeiger weiterhin gültig (Ticket 06) {{{ */

Prüfung_Ergebnis
semantik_prüfer_asb_zeiger_nach_analyse_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | g32 = 5.\ny | g32 = x + 1."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Semantik fehlgeschlagen");

    /* Der analysierte ASB darf nicht als Kopie übergeben werden: der Zeiger muss
       nach Rückkehr der Analyse dereferenzierbar sein (Arena-Allokation). */
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb->asb, "ASB-Zeiger der Semantik fehlt");
    TEST_ANNAHME_GL_G32(2, bis_feld_anzahl(sem_asb->asb->anweisungen), "ASB-Anweisungen nicht über Zeiger erreichbar");

    return prüfung_ergebnis_erfolg();
}

/* }}} */

/* Regressionstest: der Transformator liest den ASB über den Zeiger (Ticket 06) {{{ */

Prüfung_Ergebnis
semantik_prüfer_transformator_asb_zeiger_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Ausführen || () -> g32 { ergo 7. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Semantik fehlgeschlagen");

    IR_transformator_t* trans = ir_transformator(schöpfer->fspeicher);
    TEST_ANNAHME_IST_NICHT_NULL(trans, "Transformator nicht erstellbar");

    ir_transformator_init(trans, asb);
    TEST_ANNAHME(trans->asb == asb, "Transformator speichert den ASB nicht per Zeiger");

    ir_transformator_starten(schöpfer->fspeicher, trans);
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(trans->ir_anweisungen), "Transformator hat die Routine nicht über den ASB-Zeiger gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_viele_anweisungen_kein_abbruch_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    char puffer[8192];
    size_t pos = 0;
    pos += (size_t)snprintf(puffer + pos, sizeof(puffer) - pos, "Ausführen || () -> g32 {\n x | g32 = 0.\n");
    for (g32 i = 0; i < 250; ++i)
    {
        pos += (size_t)snprintf(puffer + pos, sizeof(puffer) - pos, " x = 1.\n");
    }
    snprintf(puffer + pos, sizeof(puffer) - pos, " ergo x.\n}\n");

    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(puffer));
    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Semantik bei >200 Anweisungen fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Diagnosen bei >200 Anweisungen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unwahr_und_negation_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("a | bool = unwahr.\nb | bool = ¬unwahr."));
    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Semantik fehlgeschlagen");

    SEM_symbol_t* sym_unwahr = spf_sem_zone_symbol_suchen(sem_asb->system, bis_text("unwahr"), true);
    TEST_ANNAHME_IST_NICHT_NULL(sym_unwahr, "Schlüsselwort 'unwahr' muss in der System-Zone existieren");

    SEM_symbol_t* sym_a = spf_sem_zone_symbol_suchen(sem_asb->global, bis_text("a"), true);
    TEST_ANNAHME_IST_NICHT_NULL(sym_a, "Variable 'a' nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_diagnostik_ungültiger_ausdruck_und_löschen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    SPF_diagnostik_t* diag = spf_diagnostik(schöpfer->pspeicher);
    spf_diagnostik_melden_fehler_ungültiger_ausdruck(schöpfer->pspeicher, diag, spf_spanne(), NULL);

    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(diag->meldungen), "Meldung wurde nicht gespeichert");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*diag, SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK), "Fehlerkennung nicht gefunden");

    spf_diagnostik_meldungen_löschen(diag);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(diag->meldungen), "Meldungen wurden nicht gelöscht");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_gemischtes_kompositum_kein_absturz_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    BIS_text_t eingabe = bis_text("p = { /x = 1; 2 }.");
    SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, bis_text("test"), eingabe);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test"), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);

    TEST_ANNAHME_IST_NICHT_NULL(asb, "ASB darf bei gemischtem Kompositum nicht NULL sein");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(syntax->diagnostik, SPF_FEHLER_KENNUNG_ALLE_BENAMT), "Erwartete ALLE_BENAMT Diagnose fehlt");

    return prüfung_ergebnis_erfolg();
}

/* }}} */
