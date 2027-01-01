#include "semantik_prüfungen.h"

#include "bis/feld.h"
#include "spf/asb.h"
#include "spf/zone.h"
#include "spf/senker.h"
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
    SPF_lexer_t* lexer = spf_lexer(schöpfer->fspeicher, bis_text("test.sss"), eingabe);

    BIS_Feld(SPF_glied_t) erg = spf_lexer_starten(schöpfer, lexer, 0);

    return erg;
}

SYN_asb_t*
semantik_prüfer_asb_erstellen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe)
{
    BIS_Feld(SPF_glied_t) glieder = semantik_prüfer_lex(schöpfer, eingabe);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.sss"), glieder);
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
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Datentypen Kompatibilität Phase 2"), semantik_prüfer_datentypen_kompatibel_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Schablone Layout und Alignment"), semantik_prüfer_schablone_layout_alignment_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Vorwärtsaufruf Klammer und Logik"), semantik_prüfer_vorwärtsaufruf_und_klammer_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zone über_suche=false Isolation"), semantik_prüfer_zone_über_suche_false_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("L-Value und Rückgabe-Kontrolle"), semantik_prüfer_lvalue_und_rückgabe_kontrolle_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Sprungmarken müssen in der Routine deklariert sein"), semantik_prüfer_sprungmarken_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Sicht aus Elementliste wird abgelehnt"), semantik_prüfer_sicht_aus_liste_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Feld aus Kurzformen"), semantik_prüfer_feld_aus_kurzformen_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Literal mit zu vielen Elementen"), semantik_prüfer_literal_zu_viele_elemente_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Option Varianten und Eigenschaft"), semantik_prüfer_option_varianten_und_eigenschaft_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Variante Layout, Tag-Typ & Fehler"), semantik_prüfer_variante_layout_und_fehler_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Weiche Erschöpfung, OR-Bindung & Immutabilität"), semantik_prüfer_weiche_erschöpfung_und_muster_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Operatoren zum Schieben: entfallen, Meldung nennt std/bit"), semantik_prüfer_schiebeoperatoren_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Weiche: verdeckte Konstanten und unerreichbare Zweige"), semantik_prüfer_weiche_warnungen_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Mehrfach-Rückgabe, benamtes ergo & oder_ergo"), semantik_prüfer_mehrfach_rückgabe_und_oder_ergo_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Werte ohne Anfangswert: nullbare Typen, Zuweisung vor dem Lesen"), semantik_prüfer_wert_vor_lesen_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Felder und Fälle verdecken keine Typen und Konstanten"), semantik_prüfer_mitglieder_verdecken_nichts_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Vertrag, impl, dyn, Generics & Typ-Aliase"), semantik_prüfer_vertrag_impl_und_generiks_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Speichersicherheit, Unveränderlichkeit, [*]T & Umgebung"), semantik_prüfer_speicher_sicherheit_und_umgebung_prüfen, ausgabe);
    semantik_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Tiefengrenze: Meldung statt stillem Abschneiden (sss-r3l)"), semantik_prüfer_tiefengrenze_prüfen, ausgabe);
}

Prüfung_Ergebnis
semantik_prüfer_variable_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zahl | G32 = 5."));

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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zahl | G32 = 10."));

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
    (void)prüfer;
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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || (a | G32)."));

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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> G32."));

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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> G32 { ergo 18. }"));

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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Ausführen || () -> G32 { ergo 1. }"));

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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () { }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_HAUPTMETHODE_FEHLT);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_HAUPTMETHODE_FEHLT), FEHLER_SEMANTIK_HAUPTMETHODE_FEHLT);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_ganzzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = 21."));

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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | D32 = 3,14."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Dezimalzahl");

    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(sem_asb->global, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_DEZIMAL_ZAHL, symbol->datentyp->art, "Falscher Datentyp für D32");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_text_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | Text = »Hallo«."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Textliteral");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_TEXT, symbol->datentyp->art, "Falscher Datentyp für Text");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_addition_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = 1 + 2."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Addition");

    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(sem_asb->global, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_GANZE_ZAHL, symbol->datentyp->art, "Falscher Datentyp bei Addition");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_subtraktion_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = 5 - 3."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Subtraktion");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_multiplikation_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = 4 * 3."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Multiplikation");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_binär_vergleich_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | Bool = 5 < 3."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Vergleich");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN);
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_BOOL, symbol->datentyp->art, "Vergleich muss Bool liefern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unär_minus_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = -5."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei unärem Minus");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unär_nicht_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | Bool = ¬wahr."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Negation");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zuweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = 5.\nx = 10."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Zuweisung");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zuweisung_inkompatibel_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32.\nx = »Text«."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_DATENTYP_INKOMPATIBEL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL), "Inkompatible Zuweisung muss Fehler melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_wenn_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = 0.\nwenn wahr { x = 1. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Wenn-Anweisung");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_solange_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { raus. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Solange-Anweisung");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_für_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("für i | 0..10 { raus. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Für-Anweisung");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_res_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> G32 { ergo 7. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Ergo-Anweisung");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Test"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_schablone_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt || schablone { x | G32. y | G32. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Schablone");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Punkt"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Schablone nicht gefunden");
    TEST_ANNAHME_GL_G32(1, symbol->datentyp->ist_abgeschlossen, FEHLER_SEMANTIK_DATENTYP_UNVOLLSTÄNDIG);
    TEST_ANNAHME_GL_G32(SYM_DATENTYP, symbol->art, "Falscher Symbolart");
    TEST_ANNAHME_GL_G32(8, symbol->datentyp->größe, "Schablone Punkt muss 8 Byte groß sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_option_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Farbe || variante { Rot. Grün. Blau. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Variante");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Farbe"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Variante nicht gefunden");
    TEST_ANNAHME_GL_G32(SYM_DATENTYP, symbol->art, "Falscher Symbolart");
    TEST_ANNAHME_GL_G32(1, symbol->datentyp->ist_abgeschlossen, "Variante muss abgeschlossen sein");
    TEST_ANNAHME_GL_G32(3, bis_feld_anzahl(symbol->datentyp->variante.einträge), "Variante muss 3 Einträge haben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_kompositum_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt || schablone { x | G32. y | G32. }\np | Punkt = { /x = 1; /y = 2 }."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Kompositum");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("p"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Kompositum nicht gefunden");
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_SCHABLONE, symbol->datentyp->art, "Kompositum muss Typ Schablone haben");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_eigenschaft_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Punkt || schablone { x | G32. y | G32. }\np | Punkt = { /x = 5; /y = 7 }.\nresult | G32 = p/x."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Eigenschaftszugriff");

    SEM_symbol_t* res = spf_sem_zone_symbol_suchen(sem_asb->global, bis_text("result"), true);
    TEST_ANNAHME_IST_NICHT_NULL(res, "Variable result nicht gefunden");
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_GANZE_ZAHL, res->datentyp->art, "Eigenschaft p/x muss G32 liefern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_aufruf_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Add || (a | G32; b | G32) -> G32 { ergo a + b. }\nx | G32 = Add(1; 2)."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Aufruf");

    SEM_symbol_t* sym_x = spf_sem_zone_symbol_suchen(sem_asb->global, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(sym_x, "Variable x nicht gefunden");
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_GANZE_ZAHL, sym_x->datentyp->art, "Aufruf Add muss G32 liefern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_aufruf_falsche_parameteranzahl_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Add || (a | G32; b | G32) -> G32 { ergo a + b. }\nx | G32 = Add(1)."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Falsche Parameteranzahl sollte erkannt werden");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldungen(*sem_asb->diagnostik), "Falsche Parameteranzahl muss Diagnose erzeugen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_index_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("feld | [4]G32.\nx | G32 = feld[0]."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Index-Ausdruck");

    SEM_symbol_t* sym_x = spf_sem_zone_symbol_suchen(sem_asb->global, bis_text("x"), true);
    TEST_ANNAHME_IST_NICHT_NULL(sym_x, "Variable x nicht gefunden");
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_GANZE_ZAHL, sym_x->datentyp->art, "Index auf [4]G32 muss G32 liefern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_weiter_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { weiter. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Weiter-Anweisung");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_raus_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("solange wahr { raus. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Raus-Anweisung");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_weiche_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Farbe || variante { Rot. Grün. Blau. }\n"
        "Ausführen || () -> G32 {\n"
        "    f | Farbe = Farbe/Rot.\n"
        "    x | G32 = 0.\n"
        "    weiche f {\n"
        "        Farbe/Rot => x = 1.\n"
        "        Farbe/Grün => x = 2.\n"
        "        Farbe/Blau => x = 3.\n"
        "    }\n"
        "    ergo x.\n"
        "}\n"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Weiche-Anweisung");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_res_falscher_rückgabetyp_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () -> G32 { ergo »Text«. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_DATENTYP_INKOMPATIBEL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL), "Falscher Rückgabetyp muss Fehler melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_block_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () { x | G32 = 1. { y | G32 = x + 2. } }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Block-Anweisung");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zeiger_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zeiger | *G32 = undefiniert."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Zeiger-Spezifizierung");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zeiger"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Zeiger nicht gefunden");
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_ZEIGER, symbol->datentyp->art, "Falscher Datentyp für *G32");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_feld_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Feld | [10]G32."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Feld-Spezifizierung");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Feld"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Feld nicht gefunden");
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_FELD, symbol->datentyp->art, "Falscher Datentyp für [10]G32");
    TEST_ANNAHME_GL_G32(10, symbol->datentyp->feld.anzahl, "Feldlänge muss 10 sein");
    TEST_ANNAHME_GL_G32(40, symbol->datentyp->größe, "Feldgröße [10]G32 muss 40 Byte sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_routine_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Callback | (G32) -> G32 = undefiniert."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei Routine-Spezifizierung");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Callback"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Callback nicht gefunden");
    TEST_ANNAHME_GL_G32(SPF_DATENTYP_ART_ROUTINE, symbol->datentyp->art, "Falscher Datentyp für Callback");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_bekannter_datentyp_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Zeichen | G32."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei bekanntem Datentyp");

    SEM_zone_t* zone = sem_asb->global;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, bis_text("Zeichen"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol, "Bekannter Datentyp nicht gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_unbekannter_datentyp_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Variable | UnbekannterTyp."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Unbekannter Datentyp sollte Fehler erzeugen");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP), "Unbekannter Datentyp muss Diagnose melden");

    // Die früheren Kleinschreibungen sind keine Datentypen mehr
    static const char* alte_namen[] = { "x | g32.", "x | n8.", "x | d64.", "x | text.", "x | bool.", "x | einheit." };
    for (g32 i = 0; i < (g32)(sizeof(alte_namen) / sizeof(alte_namen[0])); ++i)
    {
        asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text((char*)alte_namen[i]));
        sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
        TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Alter Typname sollte Fehler erzeugen");
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP), "Alter Typname muss unbekannt sein");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_scope_variablen_bekannt_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("a | G32 = 5.\nb | G32 = a + 1."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Variable sollte im Scope bekannt sein");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler im Scope");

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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Test || () { { inner | G32 = 5. } x | G32 = inner. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Scope-Isolation fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER), "Block-lokale Variable darf außerhalb nicht sichtbar sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_scope_innere_äussere_variablen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("a | G32 = 1.\nTest || () { a = 2. inner_a | G32 = 3. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Innere und äussere Variablen sollten erkannt werden");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_asb->diagnostik->meldungen), "Unerwartete Fehler bei inneren/äußeren Variablen");

    SEM_zone_t* global = sem_asb->global;
    SEM_symbol_t* symbol_a = spf_sem_zone_symbol_suchen(global, bis_text("a"), true);
    TEST_ANNAHME_IST_NICHT_NULL(symbol_a, "Variable 'a' sollte im globalen Scope bekannt sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_vor_verwendung_nicht_deklariert_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = 5.\nx = x + y."));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Vor Verwendung nicht deklarierte Variable sollte erkannt werden");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER), "Undeklariertes 'y' muss Fehler melden");

    return prüfung_ergebnis_erfolg();
}

/* Regressionstests für kritische Semantik-Fehler (Ticket 01) {{{ */

Prüfung_Ergebnis
semantik_prüfer_markierungen_speicher_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("für 0..10 { raus. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Für ohne Index sollte ohne Absturz analysiert werden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_schablonen_kreislauf_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("A || schablone { b | B. }\nB || schablone { a | A. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, FEHLER_SEMANTIK_ZIRKULÄR);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_asb->diagnostik, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT), FEHLER_SEMANTIK_ZIRKULÄR);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_kompositum_doppelte_eigenschaft_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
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
    (void)prüfer;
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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("x | G32 = 5.\ny | G32 = x + 1."));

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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Ausführen || () -> G32 { ergo 7. }"));

    SEM_t* sem_asb = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem_asb, "Semantik fehlgeschlagen");

    SPF_senker_t* senker = spf_senker_erstellen(schöpfer->fspeicher);
    TEST_ANNAHME_IST_NICHT_NULL(senker, "Senker nicht erstellbar");

    spf_senker_init(schöpfer->fspeicher, senker, schöpfer, asb, sem_asb);
    TEST_ANNAHME(senker->asb == asb, "Senker speichert den ASB nicht per Zeiger");

    SPF_ir_modul_t* modul = spf_senker_ausführen(senker);
    TEST_ANNAHME_IST_NICHT_NULL(modul, "IR-Modul fehlt");
    TEST_ANNAHME_IST_NICHT_NULL(spf_ir_routine_suchen(modul, bis_text("Ausführen")), "Senker hat die Routine nicht über den ASB-Zeiger gefunden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_viele_anweisungen_kein_abbruch_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    char puffer[8192];
    size_t pos = 0;
    pos += (size_t)snprintf(puffer + pos, sizeof(puffer) - pos, "Ausführen || () -> G32 {\n x | G32 = 0.\n");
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
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text("a | Bool = unwahr.\nb | Bool = ¬unwahr."));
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
    (void)prüfer;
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
    (void)prüfer;
    BIS_text_t eingabe = bis_text("p = { /x = 1; 2 }.");
    SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, bis_text("test"), eingabe);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test"), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);

    TEST_ANNAHME_IST_NICHT_NULL(asb, "ASB darf bei gemischtem Kompositum nicht NULL sein");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(syntax->diagnostik, SPF_FEHLER_KENNUNG_ALLE_BENAMT), "Erwartete ALLE_BENAMT Diagnose fehlt");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_datentypen_kompatibel_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "a | G8 = 5.\n"
        "b | N16 = 42.\n"
        "z1 | *G32 = undefiniert.\n"
        "z2 | *Text = undefiniert.\n"
        "ze | *Einheit = undefiniert.\n"
        "f4 | [4]G32.\n"
        "f8 | [8]G32.\n"
        "fs | []G32.\n"
        "ft | []Text.\n"
        "r1 | (G32) -> G32 = undefiniert.\n"
        "r2 | (G32) -> Text = undefiniert.\n"));
    SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), "Untypisierte Literale und Basis-Deklarationen dürfen keine Fehler erzeugen");

    // Vorzeichen- und Breitenregeln
    TEST_ANNAHME_GL_G32(0, sem_datentypen_kompatibel(sem->typen.g32, sem->typen.n32, true), "G32 und N32 dürfen nicht implizit kompatibel sein");
    TEST_ANNAHME_GL_G32(0, sem_datentypen_kompatibel(sem->typen.n32, sem->typen.g32, true), "N32 und G32 dürfen nicht implizit kompatibel sein");
    TEST_ANNAHME_GL_G32(1, sem_datentypen_kompatibel(sem->typen.g16, sem->typen.n8, true), "N8 muss in G16 passen");
    TEST_ANNAHME_GL_G32(0, sem_datentypen_kompatibel(sem->typen.n8, sem->typen.g16, true), "G16 darf nicht in N8 passen");
    TEST_ANNAHME_GL_G32(1, sem_datentypen_kompatibel(sem->typen.g64, sem->typen.g32, true), "G32 muss in G64 passen");
    TEST_ANNAHME_GL_G32(0, sem_datentypen_kompatibel(sem->typen.g32, sem->typen.g64, true), "G64 darf nicht implizit in G32 passen");

    // Zeiger
    SEM_datentyp_t* dt_z1 = spf_sem_zone_symbol_suchen(sem->global, bis_text("z1"), true)->datentyp;
    SEM_datentyp_t* dt_z2 = spf_sem_zone_symbol_suchen(sem->global, bis_text("z2"), true)->datentyp;
    SEM_datentyp_t* dt_ze = spf_sem_zone_symbol_suchen(sem->global, bis_text("ze"), true)->datentyp;
    TEST_ANNAHME_GL_G32(0, sem_datentypen_kompatibel(dt_z1, dt_z2, true), "*G32 und *Text dürfen nicht kompatibel sein");
    TEST_ANNAHME_GL_G32(1, sem_datentypen_kompatibel(dt_z1, dt_ze, true), "*Einheit muss zu *G32 kompatibel sein");
    TEST_ANNAHME_GL_G32(1, sem_datentypen_kompatibel(dt_ze, dt_z1, true), "*G32 muss zu *Einheit kompatibel sein");

    // Felder
    SEM_datentyp_t* dt_f4 = spf_sem_zone_symbol_suchen(sem->global, bis_text("f4"), true)->datentyp;
    SEM_datentyp_t* dt_f8 = spf_sem_zone_symbol_suchen(sem->global, bis_text("f8"), true)->datentyp;
    SEM_datentyp_t* dt_fs = spf_sem_zone_symbol_suchen(sem->global, bis_text("fs"), true)->datentyp;
    SEM_datentyp_t* dt_ft = spf_sem_zone_symbol_suchen(sem->global, bis_text("ft"), true)->datentyp;
    TEST_ANNAHME_GL_G32(0, sem_datentypen_kompatibel(dt_f4, dt_f8, true), "[4]G32 und [8]G32 dürfen nicht kompatibel sein");
    TEST_ANNAHME_GL_G32(1, sem_datentypen_kompatibel(dt_fs, dt_f4, true), "[4]G32 muss zu []G32 kompatibel sein");
    TEST_ANNAHME_GL_G32(0, sem_datentypen_kompatibel(dt_fs, dt_ft, true), "[]G32 und []Text dürfen nicht kompatibel sein");

    // Routinen
    SEM_datentyp_t* dt_r1 = spf_sem_zone_symbol_suchen(sem->global, bis_text("r1"), true)->datentyp;
    SEM_datentyp_t* dt_r2 = spf_sem_zone_symbol_suchen(sem->global, bis_text("r2"), true)->datentyp;
    TEST_ANNAHME_GL_G32(0, sem_datentypen_kompatibel(dt_r1, dt_r2, true), "(G32)->G32 und (G32)->text dürfen nicht kompatibel sein");
    TEST_ANNAHME_GL_G32(1, sem_datentypen_kompatibel(dt_r1, dt_r1, true), "Identische Routinen-Signatur muss kompatibel sein");

    // Poison-Type verhindert Kaskadenfehler
    TEST_ANNAHME_GL_G32(1, sem_datentypen_kompatibel(sem->typen.ungültig, sem->typen.g32, true), "Poison-Type muss Kaskaden verhindern");
    TEST_ANNAHME_GL_G32(1, sem_datentypen_kompatibel(sem->typen.g32, sem->typen.ungültig, true), "Poison-Type muss Kaskaden verhindern");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_schablone_layout_alignment_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Gemischt || schablone {\n"
        "    a | G8.\n"
        "    b | G64.\n"
        "    c | G8.\n"
        "}\n"));

    SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), "Unerwartete Fehler bei Schablonen-Layout");

    SEM_symbol_t* sym = spf_sem_zone_symbol_suchen(sem->global, bis_text("Gemischt"), true);
    TEST_ANNAHME_IST_NICHT_NULL(sym, "Schablone Gemischt nicht gefunden");
    TEST_ANNAHME_GL_G32(8, sym->datentyp->ausrichtung, "Ausrichtung von Gemischt muss 8 sein");
    TEST_ANNAHME_GL_G32(24, sym->datentyp->größe, "Größe von Gemischt (G8 + 7 Pad + G64 + G8 + 7 Tail-Pad) muss 24 sein");

    SEM_datentyp_schablone_eigenschaft_t* ea = bis_feld_zgr_element(sym->datentyp->schablone.eigenschaften, 0);
    SEM_datentyp_schablone_eigenschaft_t* eb = bis_feld_zgr_element(sym->datentyp->schablone.eigenschaften, 1);
    SEM_datentyp_schablone_eigenschaft_t* ec = bis_feld_zgr_element(sym->datentyp->schablone.eigenschaften, 2);
    TEST_ANNAHME_GL_G32(0, ea->versatz, "Versatz von a muss 0 sein");
    TEST_ANNAHME_GL_G32(8, eb->versatz, "Versatz von b (G64) muss auf 8 ausgerichtet sein");
    TEST_ANNAHME_GL_G32(16, ec->versatz, "Versatz von c muss 16 sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_vorwärtsaufruf_und_klammer_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Ausführen || () -> G32 {\n"
        "    x | G32 = (1 + 2) * 3.\n"
        "    ok | Bool = wahr ∧ ¬unwahr ∨ unwahr.\n"
        "    wenn ok {\n"
        "        ergo Helfer(x).\n"
        "    }\n"
        "    ergo 0.\n"
        "}\n"
        "Helfer || (n | G32) -> G32 {\n"
        "    ergo n + 1.\n"
        "}\n"));

    SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), "Vorwärtsaufruf, Klammerausdruck und Logik dürfen keine Fehler erzeugen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_zone_über_suche_false_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Punkt || schablone { x | G32. }\n"
        "p | Punkt = { /x = 1 }.\n"
        "z | G32 = p/G32.\n"));

    SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
    TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_EIGENSCHAFT_NICHT_GEFUNDEN),
        "p/G32 darf globalen Typ G32 nicht über Schablonen-Zone auflösen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_lvalue_und_rückgabe_kontrolle_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Nicht-L-Value Zuweisung
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text("5 = 10."));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldungen(*sem1->diagnostik), "Zuweisung an Literal 5 muss Fehler melden");

    // 2. Fehlende Rückgabe bei wenn ohne sonst
    SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Fehlt || (b | Bool) -> G32 { wenn b { ergo 1. } }"));
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_RÜCKGABE_FEHLT),
        "wenn ohne sonst darf nicht als vollständige Rückgabe gelten");

    // 3. Vollständige Rückgabe mit wenn + sonst
    SYN_asb_t* asb3 = semantik_prüfer_asb_erstellen(schöpfer, bis_text("Vollständig || (b | Bool) -> G32 { wenn b { ergo 1. } sonst { ergo 2. } }"));
    SEM_t* sem3 = semantik_prüfer_semantik_ausführen(schöpfer, asb3, false);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem3->diagnostik->meldungen), "wenn+sonst mit ergo in beiden Zweigen muss fehlerfrei sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_sprungmarken_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Marke vorhanden: vorwärts und rückwärts
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Gut || () -> G32 { i | G32 = 0. <anfang>. i += 1. wenn i < 3 { sprung anfang. } sprung ende. <ende>. ergo i. }"));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, false);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem1->diagnostik->meldungen), "vorhandene Marken müssen fehlerfrei sein");

    // 2. Marke fehlt (sss-6cb)
    SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Fehlt || () -> G32 { sprung nirgends. ergo 1. }"));
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTE_MARKE),
        "sprung auf unbekannte Marke muss gemeldet werden");

    // 3. Marke einer anderen Routine zählt nicht
    SYN_asb_t* asb3 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "A || () { <hier>. }\n"
        "B || () { sprung hier. }\n"));
    SEM_t* sem3 = semantik_prüfer_semantik_ausführen(schöpfer, asb3, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem3->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTE_MARKE),
        "Marken gelten nur innerhalb ihrer Routine");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_sicht_aus_liste_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // sss-u10: unbenannte Elemente an eine Sicht werden abgelehnt, leeres { } bleibt gültig
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text("s | []G32 = { 1; 2 }.\n"));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem1->diagnostik, SPF_FEHLER_KENNUNG_SICHT_AUS_LISTE),
        "Elementliste an eine Sicht muss abgelehnt werden");

    SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text("s | []G32 = { }.\n"));
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, false);
    TEST_ANNAHME_GL_G32(0, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_SICHT_AUS_LISTE),
        "leeres { } an eine Sicht bleibt gültig");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_feld_aus_kurzformen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // sss-phm: `/Fall` ohne '=' ist ein Element, `/name = …` ein Feld
    static const struct
    {
        const char* zeile;
        g32 kennung; // erwartete Meldung, -1: fehlerfrei
    } fälle[] = {
        { "a | [2]Farbe = { /Rot; /Grün }.\n", -1 },
        { "a | [1]Farbe = { /Rot }.\n", -1 },
        { "a | [3]Form = { /Kreis(2); /Eck { /seite = 3 }; /Leer }.\n", -1 },
        { "a | [2][2]Farbe = { { /Rot; /Grün }; { /Grün; /Rot } }.\n", -1 },
        { "a | Bild = { /Rot; 3 }.\n", -1 },
        { "a | [2]Farbe = { /Rot; /Lila }.\n", SPF_FEHLER_KENNUNG_EIGENSCHAFT_NICHT_GEFUNDEN },
        { "a | [2]Farbe = { /Rot; /x = 1 }.\n", SPF_FEHLER_KENNUNG_BENAMTE_EIGENSCHAFT },
        { "a | []Farbe = { /Rot; /Grün }.\n", SPF_FEHLER_KENNUNG_SICHT_AUS_LISTE },
        { "a | Punkt = { /x; /y }.\n", SPF_FEHLER_KENNUNG_GLIED_ERWARTET },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        char quelle[512];
        snprintf(quelle, sizeof(quelle),
            "Farbe || variante { Rot. Grün. }\n"
            "Form || variante { Leer. Kreis | G32. Eck | { seite | G32. }. }\n"
            "Punkt || schablone { x, y | G32. }\n"
            "Bild || schablone { farbe | Farbe. größe | G32. }\n"
            "%s", fälle[i].zeile);
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
        if (fälle[i].kennung < 0)
        {
            TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), fälle[i].zeile);
        }
        else
        {
            TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem->diagnostik, fälle[i].kennung), fälle[i].zeile);
        }
    }

    // Fehlt nur das '=', meldet es weiterhin der Parser
    static const char* ohne_zuweisung[] = { "p = { /x 5 }.", "p = { /x: 5 }.", "p = { /x = 5; /y }." };
    for (size_t i = 0; i < sizeof(ohne_zuweisung) / sizeof(ohne_zuweisung[0]); ++i)
    {
        SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, bis_text("test"), bis_text((char*)ohne_zuweisung[i]));
        BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
        SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test"), glieder);
        spf_syn_starten(syntax, 0);
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(syntax->diagnostik, SPF_FEHLER_KENNUNG_GLIED_ERWARTET),
            ohne_zuweisung[i]);
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_literal_zu_viele_elemente_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // sss-svt0: überzählige Elemente schrieb der Senker hinter das Feld bzw. über das erste Feld der schablone
    static const struct
    {
        const char* zeile;
        w32 zu_viele;
    } fälle[] = {
        { "a | [2]G32 = { 1; 2 }.\n", false },
        { "a | [3]G32 = { 1; 2 }.\n", false },
        { "a | [2]G32 = { }.\n", false },
        { "a | Punkt = { 1; 2 }.\n", false },
        { "a | Punkt = { 1 }.\n", false },
        { "a | G32 = { }.\n", false },
        { "a | [2]G32 = { 1; 2; 3 }.\n", true },
        { "a | [2][2]G32 = { { 1; 2 }; { 3; 4; 5 } }.\n", true },
        { "a | [1]Farbe = { /Rot; /Grün }.\n", true },
        { "a | Punkt = { 1; 2; 3 }.\n", true },
        { "a | Punkt = { 1; 2; /Rot }.\n", true },
        { "a | Kiste = { /inhalt = { 1; 2; 3 } }.\n", true },
        { "a | G32 = { 1 }.\n", true },
        { "a | G32 = { »text« }.\n", true },
        { "a | Farbe = { /Rot }.\n", true },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        char quelle[512];
        snprintf(quelle, sizeof(quelle),
            "Farbe || variante { Rot. Grün. }\n"
            "Punkt || schablone { x, y | G32. }\n"
            "Kiste || schablone { inhalt | [2]G32. }\n"
            "%s", fälle[i].zeile);
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
        // Genau eine Meldung: keine Folgefehler
        TEST_ANNAHME_GL_G32(fälle[i].zu_viele ? 1 : 0, bis_feld_anzahl(sem->diagnostik->meldungen), fälle[i].zeile);
        if (fälle[i].zu_viele)
        {
            TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_ZU_VIELE_ELEMENTE),
                fälle[i].zeile);
        }
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_option_varianten_und_eigenschaft_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Farbe || variante { Rot. Grün. Blau. }\n"
        "f | Farbe = Farbe/Rot.\n"));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, false);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem1->diagnostik->meldungen), "Farbe/Rot muss fehlerfrei auflösen");

    SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Farbe || variante { Rot. Grün. Blau. }\n"
        "g | Farbe = Farbe/Unbekannt.\n"));
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_EIGENSCHAFT_NICHT_GEFUNDEN),
        "Unbekannte Option-Variante Farbe/Unbekannt muss Fehler melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_variante_layout_und_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Kompaktes reines Tag-Layout mit variante(n8) & expliziten Diskriminanten
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Status || variante(N8) { Ok = 0. Warnung = 1. Fehler = 255. }\n"));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, false);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem1->diagnostik->meldungen), "variante(N8) muss fehlerfrei sein");
    SEM_symbol_t* sym1 = spf_sem_zone_symbol_suchen(sem1->global, bis_text("Status"), true);
    TEST_ANNAHME_IST_NICHT_NULL(sym1, "Status nicht gefunden");
    TEST_ANNAHME_GL_G32(1, (g32)sym1->datentyp->größe, "Reine variante(N8) muss Groesse 1 haben");
    TEST_ANNAHME_GL_G32(0, sym1->datentyp->variante.hat_payload, "Reine variante darf kein Payload haben");
    SEM_datentyp_variante_eintrag_t* e2 = bis_feld_zgr_element(sym1->datentyp->variante.einträge, 2);
    TEST_ANNAHME_GL_G32(255, (g32)e2->tag, "Fehler-Diskriminante muss 255 sein");

    // 2. Ungueltiger Tag-Typ (kein Ganzzahltyp)
    SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Kaputt || variante(Text) { A. }\n"));
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_VARIANTE_FEHLER),
        "Nicht-Ganzzahl Tag-Typ muss Fehler melden");

    // 3. Doppelte Diskriminante
    SYN_asb_t* asb3 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Doppelt || variante { A = 5. B = 5. }\n"));
    SEM_t* sem3 = semantik_prüfer_semantik_ausführen(schöpfer, asb3, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem3->diagnostik, SPF_FEHLER_KENNUNG_VARIANTE_FEHLER),
        "Doppelte Diskriminante muss Fehler melden");

    // 4. Payload-Defaultwert verboten
    SYN_asb_t* asb4 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Alt || variante { A | G32 = 5. }\n"));
    SEM_t* sem4 = semantik_prüfer_semantik_ausführen(schöpfer, asb4, false);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem4->diagnostik, SPF_FEHLER_KENNUNG_VARIANTE_FEHLER),
        "Payload-Defaultwert muss Fehler melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_weiche_erschöpfung_und_muster_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Nicht erschoepfend: Variante Blau fehlt
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Farbe || variante { Rot. Grün. Blau. }\n"
        "Ausführen || () -> G32 {\n"
        "    f | Farbe = /Rot.\n"
        "    ergo weiche f { /Rot => 1. /Grün => 2. }.\n"
        "}\n"));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem1->diagnostik, SPF_FEHLER_KENNUNG_WEICHE_NICHT_ERSCHÖPFEND),
        "Fehlende Variante Blau muss Erschoepfungsfehler melden");

    // 2. Guard zaehlt NICHT als vollstaendige Abdeckung
    SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Farbe || variante { Rot. Grün. Blau. }\n"
        "Ausführen || () -> G32 {\n"
        "    f | Farbe = /Rot.\n"
        "    ergo weiche f { /Rot wenn wahr => 1. /Grün => 2. /Blau => 3. }.\n"
        "}\n"));
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_WEICHE_NICHT_ERSCHÖPFEND),
        "Geguardeter Arm darf Variante nicht erschoepfend abdecken");

    // 3. Ganzzahl-Bereiche ..0, 0..=9, 10.. sind ohne sonst vollstaendig erschoepfend
    SYN_asb_t* asb3 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Ausführen || () -> G32 {\n"
        "    x | G32 = 5.\n"
        "    ergo weiche x { ..0 => -1. 0..=9 => 0. 10.. => 1. }.\n"
        "}\n"));
    SEM_t* sem3 = semantik_prüfer_semantik_ausführen(schöpfer, asb3, true);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem3->diagnostik->meldungen),
        "Lueckenlose Ganzzahlbereiche muessen ohne sonst erschoepfend sein");

    // Sichten: Die Muster müssen jede Länge abdecken (sss-l40a)
    static const struct { char* arme; w32 erschöpfend; } sichten[] = {
        { "[a; b] => 1.", false },
        { "[a; ..] => 1.", false },
        { "[] => 0. [a; b; ..] => 1.", false },
        { "[] => 0. [1; ..] => 1.", false },
        { "[] => 0. [a; ..] wenn a > 0 => 1.", false },
        { "[..] => 1.", true },
        { "[a; b; ..] => 2. [] => 0. [a] => 1.", true },
        { "[] ∨ [*] => 0. [*; *; ..] als alle => 1.", true },
        { "[a; b] => 1. sonst => 0.", true },
    };
    for (size_t i = 0; i < sizeof(sichten) / sizeof(sichten[0]); ++i)
    {
        char* quelle = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, 256);
        snprintf(quelle, 256, "Ausführen || () -> G32 { s | []G32. ergo weiche s { %s }. }\n", sichten[i].arme);
        SEM_t* sem = semantik_prüfer_semantik_ausführen(
            schöpfer, semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle)), true);
        TEST_ANNAHME_GL_G32(sichten[i].erschöpfend ? 0 : 1, bis_feld_anzahl(sem->diagnostik->meldungen), sichten[i].arme);
        TEST_ANNAHME(sichten[i].erschöpfend ||
            spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_WEICHE_NICHT_ERSCHÖPFEND), sichten[i].arme);
    }

    // 4. OR-Muster mit abweichenden Bindings -> Fehler
    SYN_asb_t* asb4 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Form || variante { Kreis | G32. Quadrat | G32. }\n"
        "Ausführen || () -> G32 {\n"
        "    f | Form = /Kreis(3).\n"
        "    ergo weiche f { /Kreis(a) ∨ /Quadrat(b) => a. sonst => 0. }.\n"
        "}\n"));
    SEM_t* sem4 = semantik_prüfer_semantik_ausführen(schöpfer, asb4, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem4->diagnostik, SPF_FEHLER_KENNUNG_MUSTER_ODER_BINDUNG),
        "OR-Muster mit unterschiedlichen Bindungsnamen muss Fehler melden");

    // 5. Gebundene Muster-Variable darf nicht mutiert werden + wert ausserhalb weiche -> Fehler
    SYN_asb_t* asb5 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Form || variante { Kreis | G32. }\n"
        "Ausführen || () -> G32 {\n"
        "    f | Form = /Kreis(3).\n"
        "    weiche f { /Kreis(r) => { r = 10. } }\n"
        "    wert 5.\n"
        "    ergo 0.\n"
        "}\n"));
    SEM_t* sem5 = semantik_prüfer_semantik_ausführen(schöpfer, asb5, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem5->diagnostik, SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK),
        "Mutation einer gebundenen Muster-Variable muss Fehler melden");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem5->diagnostik, SPF_FEHLER_KENNUNG_UNGÜLTIGER_BEREICH_ANWEISUNG),
        "wert ausserhalb von weiche muss Fehler melden");

    return prüfung_ergebnis_erfolg();
}

// Warnungen E0067 (Konstante verdeckt) und E0068 (Zweig unerreichbar), sss-k8jl
Prüfung_Ergebnis
semantik_prüfer_weiche_warnungen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
#define QS_W "EINS || 1.\nZWEI || 2.\nbreite || 5.\n" \
    "O || variante { Etwas | G32. Nichts. }\n" \
    "P || schablone { breite | G32. höhe | G32. }\n" \
    "Z || schablone { }\nimpl Z { DREI | G32 = 3. }\n"

    static const struct { char* quelle; g32 verdeckt; g32 unerreichbar; } fälle[] = {
        { QS_W "R || (a | G32) -> G32 { ergo weiche a { EINS => 1. ZWEI => 2. sonst => 0. }. }", 2, 1 },
        { QS_W "R || (o | O) { wenn /Etwas(EINS) = o { } solange /Etwas(ZWEI) = o { raus. } }", 2, 0 },
        { QS_W "R || (p | P) { weiche p { { /breite = EINS; .. } => { } } }", 1, 0 },
        { QS_W "R || (a | G32) { LOKAL || 7. weiche a { LOKAL => { } } }", 1, 0 },
        { QS_W "R || (f | [?n]G32) -> G32 { ergo weiche 3 { n => 1. }. }", 1, 0 },
        // je Stelle nur eine Meldung, auch bei mehreren Ausprägungen
        { QS_W "G || (x | ?T) -> G32 { ergo weiche 3 { EINS => 1. sonst => 2. }. }\n"
               "R || () -> G32 { ergo G(1) + G(wahr) + G(»a«). }", 1, 1 },
        { QS_W "R || (a | G32) { weiche a { 1 => { } * => { } 2 => { } sonst => { } } }", 0, 1 },
        { QS_W "R || (o | O) { weiche o { x => { } /Nichts => { } } }", 0, 1 },
        { QS_W "R || (s | []G32) { weiche s { [..] => { } sonst => { } } }", 0, 1 },
        { QS_W "R || (s | []G32) { weiche s { [a; b] => { } [a; ..] => { } sonst => { } } }", 0, 0 },
        // Vergleiche mit Konstanten, gewollte Bindungen und Bedingungen bleiben still
        { QS_W "R || (a | G32) -> G32 { ergo weiche a { Z/DREI => 1. x wenn x == EINS => 2. sonst => 0. }. }", 0, 0 },
        { QS_W "R || (p | P) { weiche p { { /breite; /höhe } => { } } }", 0, 0 },
        { QS_W "R || (a | G32) { weiche a { * als EINS => { } } }", 0, 0 },
        { QS_W "R || (a | G32) { v |= a. weiche v { a => { } } weiche v { v => { } } }", 0, 0 },
        { QS_W "R || (a | G32) { für i | 0..2 { weiche a { i => { } } } }", 0, 0 },
        { QS_W "R || (o | O) { weiche o { /Etwas(x) => { } /Nichts => { } sonst => { } } }", 0, 0 },
    };
#undef QS_W

    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(fälle[i].quelle));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
        g32 verdeckt = 0;
        g32 unerreichbar = 0;
        for (g32 k = 0; k < bis_feld_anzahl(sem->diagnostik->meldungen); ++k)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, k);
            verdeckt += m->fehler->kennung == SPF_FEHLER_KENNUNG_KONSTANTE_VERDECKT;
            unerreichbar += m->fehler->kennung == SPF_FEHLER_KENNUNG_ZWEIG_UNERREICHBAR;
        }
        TEST_ANNAHME(!spf_diagnostik_hat_fehler(*sem->diagnostik), fälle[i].quelle);
        TEST_ANNAHME_GL_G32(fälle[i].verdeckt, verdeckt, fälle[i].quelle);
        TEST_ANNAHME_GL_G32(fälle[i].unerreichbar, unerreichbar, fälle[i].quelle);
    }

    return prüfung_ergebnis_erfolg();
}

// `<|` und `|>` gibt es nicht mehr: genau eine Meldung (E0069), die den Ersatz nennt
Prüfung_Ergebnis
semantik_prüfer_schiebeoperatoren_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    static const struct { char* quelle; char* ersatz; } fälle[] =
    {
        { "R || (a | N32) -> N32 { ergo a <| 3. }", "Bit/SchiebeLinks(zahl; weite)" },
        { "R || (a | N32) -> N32 { ergo (a + 1 |> 3) % 2. }", "Bit/SchiebeRechts(zahl; weite)" },
        { "R || (a | N8) -> G64 { x | G64 = 1 <| a. ergo x. }", "Bit/SchiebeLinks(zahl; weite)" },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_Feld(SPF_glied_t) glieder = semantik_prüfer_lex(schöpfer, bis_text(fälle[i].quelle));
        SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.sss"), glieder);
        SYN_asb_t* asb = spf_syn_starten(syntax, 0);
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
        g32 andere = bis_feld_anzahl(sem->diagnostik->meldungen);
        g32 treffer = 0;
        for (g32 k = 0; k < bis_feld_anzahl(syntax->diagnostik.meldungen); ++k)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(syntax->diagnostik.meldungen, k);
            w32 passt = m->fehler->kennung == SPF_FEHLER_KENNUNG_SCHIEBEOPERATOR &&
                strstr(m->fehler->text.daten, fälle[i].ersatz) != NULL;
            treffer += passt;
            andere += !passt;
        }
        TEST_ANNAHME_GL_G32(1, treffer, fälle[i].quelle);
        TEST_ANNAHME_GL_G32(0, andere, fälle[i].quelle);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_mehrfach_rückgabe_und_oder_ergo_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Gueltige Mehrfach-Rueckgabe (unbenamt, benamt, nacktes ergo, *, Zuweisung, oder_ergo)
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "FehlerOpt || variante { Nichts. Etwas | G32. }\n"
        "Teile || (a | G64; b | G64) -> (G64; G64) {\n"
        "    ergo a : b; a % b.\n"
        "}\n"
        "Sicher || (a | G32; b | G32) -> (resultat | G32 = 0; fehler | FehlerOpt = /Nichts) {\n"
        "    wenn b == 0 { ergo fehler = /Etwas(1). }\n"
        "    ergo a : b.\n"
        "}\n"
        "Leer || () -> (n | G32 = 3; ok | Bool = wahr) { ergo. }\n"
        "Hülle || (a | G32; b | G32) -> (erg | G32; fehler | FehlerOpt = /Nichts) {\n"
        "    v |= Sicher(a; b) oder_ergo.\n"
        "    ergo erg = v.\n"
        "}\n"
        "Ausführen || () -> G32 {\n"
        "    q; r |= Teile(17; 5).\n"
        "    q2 | G64; r2 | G64 = Teile(20; 6).\n"
        "    q3; * |= Teile(9; 4).\n"
        "    *; r3 |= Teile(9; 4).\n"
        "    q; r = Teile(10; 3).\n"
        "    w; f |= Hülle(8; 2).\n"
        "    ergo w.\n"
        "}\n"));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem1, "Semantik fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem1->diagnostik->meldungen),
        "Gueltige Mehrfach-Rueckgabe und oder_ergo duerfen keine Fehler melden");

    // 2. Falsche Anzahl bei positionaler Mehrfach-Rueckgabe
    SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Falsch || () -> (G64; G64) { ergo 1. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"));
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
        "Zu wenige Rueckgabewerte in ergo ohne Standardwert muessen Fehler melden");

    // 3. Unbekannter benamter Rueckgabe-Slot & Mischen von benamt/positional
    SYN_asb_t* asb3 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Benamt || () -> (a | G32; b | G32) {\n"
        "    wenn wahr { ergo unbekannt = 1. }\n"
        "    ergo a = 1; 2.\n"
        "}\n"
        "Ausführen || () -> G32 { ergo 0. }\n"));
    SEM_t* sem3 = semantik_prüfer_semantik_ausführen(schöpfer, asb3, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem3->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER),
        "Unbekannter benamter Rueckgabe-Slot muss Fehler melden");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem3->diagnostik, SPF_FEHLER_KENNUNG_ALLE_BENAMT),
        "Mischen von benamter und positionaler Rueckgabe muss Fehler melden");

    // 4. Falsche Zielanzahl bei Mehrfach-Bindung & Zuweisung an unveraenderliche Muster-Bindung
    SYN_asb_t* asb4 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Opt || variante { Nichts. Etwas | G64. }\n"
        "Teile || (a | G64; b | G64) -> (G64; G64) { ergo a : b; a % b. }\n"
        "Ausführen || () -> G32 {\n"
        "    a; b; c |= Teile(10; 3).\n"
        "    o | Opt = /Etwas(1).\n"
        "    weiche o {\n"
        "        /Etwas(k) => { k; * = Teile(10; 3). }\n"
        "        /Nichts => {}\n"
        "    }\n"
        "    ergo 0.\n"
        "}\n"));
    SEM_t* sem4 = semantik_prüfer_semantik_ausführen(schöpfer, asb4, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem4->diagnostik, SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK),
        "Falsche Zielanzahl bzw. Mutation unveraenderlicher Bindung muss Fehler melden");

    // 5. Je Ziel zuweisen oder deklarieren (sss-6mhq): `x =`, `y |`, `y | T` und `||=`
    static const struct { const char* rumpf; g32 kennung; } ziele[] = {
        { "x; y | N32 = X(). ergo G32(x + y).", 0 },
        { "y | N32 = 0. x; y ||= X(). ergo 0.", SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG },
        { "x; * ||= X(). ergo 0.", SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG },
        { "p; y ||= X(). ergo 0.", SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG },
        { "Glob; y ||= X(). ergo 0.", SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG },
        { "Glob =; y |= X(). ergo 0.", 0 },
        { "a; a ||= X(). ergo 0.", SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN },
        { "x; y |= X(). ergo 0.", SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN },
        { "z =; y |= X(). ergo 0.", SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER },
        // Felder, Elemente und `*zeiger` (sss-kb6g): immer zugewiesen, nie deklariert
        { "s/a; y |= X(). ergo G32(s/a + y).", 0 },
        { "f[0]; s/a = X(). ergo 0.", 0 },
        { "*s/z; f[x] = X(). ergo 0.", 0 },
        { "f[1] =; y | N32 = X(). ergo 0.", 0 },
        { "y |; (s/a) = X(). ergo 0.", 0 },
        { "s/a; y ||= X(). ergo 0.", 0 },
        { "mit s. a; y ||= X(). ergo 0.", 0 },
        { "s/a; x ||= X(). ergo 0.", SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG },
        { "s/b; y |= X(). ergo 0.", SPF_FEHLER_KENNUNG_EIGENSCHAFT_NICHT_GEFUNDEN },
        { "s/t; y |= X(). ergo 0.", SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL },
        { "f[0..1] =; y |= Sichten(). ergo 0.", SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT },
        { "ps/a; y |= X(). ergo 0.", SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT },
        { "f[y]; y |= X(). ergo 0.", SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER },
    };
    for (g32 i = 0; i < (g32)(sizeof(ziele) / sizeof(ziele[0])); ++i)
    {
        char* quelle = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, 512);
        snprintf(quelle, 512,
            "Glob | N32 = 1.\n"
            "S || schablone { a | N32. t | Text. z | *N32. }\n"
            "X || () -> (N32; N32) { ergo 7; 8. }\n"
            "Sichten || () -> ([]N32; N32) { ergo {}; 8. }\n"
            "Ausführen || (p | N32; ps | S) -> G32 { x | N32 = 1. f | [2]N32. s | S = { /z = &x }. %s }\n",
            ziele[i].rumpf);
        SEM_t* sem = semantik_prüfer_semantik_ausführen(
            schöpfer, semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle)), true);
        TEST_ANNAHME_GL_G32(ziele[i].kennung == 0 ? 0 : 1, bis_feld_anzahl(sem->diagnostik->meldungen), ziele[i].rumpf);
        if (ziele[i].kennung != 0)
        {
            TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem->diagnostik, ziele[i].kennung), ziele[i].rumpf);
        }
    }

    // Auf Dateiebene: neue Namen sind globale Variablen (sss-hndk)
    static const struct { const char* datei; g32 kennung; } datei_ziele[] = {
        { "a; b |= X(). Lies || () -> G32 { ergo a + b + Glob. }", 0 },
        { "Lies || () -> G32 { ergo a. } c |= b + 1. a; b |= X().", 0 },
        { "Glob =; a |= X(). Lies || () -> G32 { ergo a. }", 0 },
        { "a; b ||= X(). Lies || () -> G32 { ergo a + b. }", 0 },
        { "Glob; a |= X().", SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN },
        { "Glob; a ||= X().", SPF_FEHLER_KENNUNG_MEHRFACHBINDUNG },
        { "a | Text; b |= X().", SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL },
        { "a; b; c |= X(). Lies || () -> G32 { ergo a. }", SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK },
        { "fehlt =; a |= X().", SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER },
        // Der eigene Anfangswert liest die Variable, direkt oder über andere (sss-jhgk)
        { "N || (n | G32) -> G32 { ergo n. } a |= N(a).", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT },
        { "a |= a + 1.", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT },
        { "a | G32 = a + 1.", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT },
        { "a | G32 = b + 1. b | G32 = a + 1.", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT },
        { "Z || (n | G32) -> (G32; G32) { ergo n; n. } a; b |= Z(a).", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT },
        { "a |= &a.", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT },
        { "K || schablone { z | *K. } a | *K = &a/z.", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT },
        { "a |= (n | G32) -> G32 { ergo a(n). }.", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT },
        // Kein Lesen vor dem Anfangswert: die eigene Adresse, und Rümpfe laufen später
        { "K || schablone { z | *K. } a | K = { /z = &a }.", 0 },
        { "a | (G32) -> G32 = (n | G32) -> G32 { ergo a(n). }.", 0 },
        { "a |= L(). L || () -> G32 { ergo a. }", 0 },
    };
    for (g32 i = 0; i < (g32)(sizeof(datei_ziele) / sizeof(datei_ziele[0])); ++i)
    {
        char* quelle = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, 512);
        snprintf(quelle, 512,
            "Glob | G32 = 1.\nX || () -> (G32; G32) { ergo 7; 8. }\n%s\nAusführen || () -> G32 { ergo Glob. }\n",
            datei_ziele[i].datei);
        SEM_t* sem = semantik_prüfer_semantik_ausführen(
            schöpfer, semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle)), true);
        TEST_ANNAHME_GL_G32(
            datei_ziele[i].kennung == 0 ? 0 : 1, bis_feld_anzahl(sem->diagnostik->meldungen), datei_ziele[i].datei);
        if (datei_ziele[i].kennung != 0)
        {
            TEST_ANNAHME_GL_G32(
                1, spf_diagnostik_hat_meldung(*sem->diagnostik, datei_ziele[i].kennung), datei_ziele[i].datei);
        }
    }

    // 5. oder_ergo mit inkompatiblem Fehlertyp in umgebender Routine
    SYN_asb_t* asb5 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "FehlerA || variante { Nichts. A. }\n"
        "FehlerB || variante { Nichts. B. }\n"
        "F || () -> (G32; FehlerA) { ergo 1; /Nichts. }\n"
        "G || () -> (G32; FehlerB) {\n"
        "    x |= F() oder_ergo.\n"
        "    ergo x; /Nichts.\n"
        "}\n"
        "Ausführen || () -> G32 { ergo 0. }\n"));
    SEM_t* sem5 = semantik_prüfer_semantik_ausführen(schöpfer, asb5, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem5->diagnostik, SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL),
        "Inkompatibler Fehlertyp bei oder_ergo muss Fehler melden");

    // 6. Rückgaben sind keine Variablen; ausgelassene brauchen einen Standardwert; Standards stehen zur Erstellungszeit fest
    static const char* const ohne_standard[] = {
        "F || () -> (a | G32; b | G32 = 0) { ergo b = 1. }\nAusführen || () -> G32 { ergo 0. }\n",
        "F || () -> (a | G32; b | G32 = 0) { ergo. }\nAusführen || () -> G32 { ergo 0. }\n",
        "F || () -> (a | G32; b | G32) { ergo 1. }\nAusführen || () -> G32 { ergo 0. }\n",
        "F || () -> (a | G32 = 0; b | G32 = 0) { ergo a = 1. }\nG || () -> (G32; G32) { ergo 1. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n",
        "F || () -> (a | G32; b | G32 = 0) { a = 1. ergo b = 1. }\nAusführen || () -> G32 { ergo 0. }\n",
        "G || () -> G32 { ergo 1. }\nF || () -> (a | G32 = G(); b | G32) { ergo a; 1. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n",
        "F || () -> (a | G32 = nichts; b | G32) { ergo 1; 2. }\nAusführen || () -> G32 { ergo 0. }\n",
        "F || () -> (a | G32; a | G32) { ergo 1; 2. }\nAusführen || () -> G32 { ergo 0. }\n",
    };
    static const g32 erwartet_fehler[] = {1, 1, 1, 1, 1, 1, 1, 1};
    for (g32 i = 0; i < (g32)(sizeof(ohne_standard) / sizeof(ohne_standard[0])); ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text((char*)ohne_standard[i]));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
        TEST_ANNAHME(bis_feld_anzahl(sem->diagnostik->meldungen) >= erwartet_fehler[i],
            "Diese Rückgaben müssen einen Fehler melden");
    }

    // 7. oder_ergo füllt die übrigen Rückgaben: Standard, sonst null; ein Zeiger hat beides nicht
    SYN_asb_t* asb7 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Fehler || variante { Nichts. Kaputt. }\n"
        "F || () -> (G32; Fehler) { ergo 1; /Nichts. }\n"
        "g | G32.\n"
        "Gut || () -> (n | G32; z | *G32 = &g; fehler | Fehler = /Nichts) { x |= F() oder_ergo. ergo x; &g. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"));
    SEM_t* sem7 = semantik_prüfer_semantik_ausführen(schöpfer, asb7, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem7, "Semantik fehlgeschlagen");
    TEST_ANNAHME(bis_feld_anzahl(sem7->diagnostik->meldungen) >= 1,
        "Ein Standardwert mit Adresse steht nicht zur Erstellungszeit fest");
    SYN_asb_t* asb8 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Fehler || variante { Nichts. Kaputt. }\n"
        "F || () -> (G32; Fehler) { ergo 1; /Nichts. }\n"
        "G || (p | *G32) -> (z | *G32; fehler | Fehler) { x |= F() oder_ergo. ergo p; /Nichts. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"));
    SEM_t* sem8 = semantik_prüfer_semantik_ausführen(schöpfer, asb8, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem8, "Semantik fehlgeschlagen");
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem8->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
        "oder_ergo kann einen Zeiger ohne Standardwert nicht füllen");

    return prüfung_ergebnis_erfolg();
}

// sss-grnw: Ein Feld oder Fall ist nur über seinen Typ erreichbar und verdeckt darum in den folgenden nichts
Prüfung_Ergebnis
semantik_prüfer_mitglieder_verdecken_nichts_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
#define QM_K "Punkt || schablone { a | G32. }\nN || 4.\n"
    static const struct { const char* text; g32 kennung; } fälle[] = {
        { QM_K "T || schablone { Punkt | G32. q | Punkt. r | *Punkt. s | []Punkt. }", 0 },
        { QM_K "T || schablone { Punkt | Punkt. q | Punkt = { /a = 1 }. }", 0 },
        { QM_K "T || schablone { N | G32. q | [N]G32. }", 0 },
        { QM_K "T || vereinigung { Punkt | G32. q | Punkt. }", 0 },
        { QM_K "T || variante { Punkt | Punkt. B | Punkt. C | *Punkt. }", 0 },
        { QM_K "T || variante { N = 5. B = N. }", 0 },
        { "T || schablone { a | G32. b | a. }", SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP },
        { "T || variante { A = 3. B = A. }", SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER },
    };
#undef QM_K
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text((char*)fälle[i].text));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, false);
        TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
        TEST_ANNAHME_GL_G32(fälle[i].kennung != 0, bis_feld_anzahl(sem->diagnostik->meldungen), (char*)fälle[i].text);
        TEST_ANNAHME(fälle[i].kennung == 0 || spf_diagnostik_hat_meldung(*sem->diagnostik, fälle[i].kennung),
            (char*)fälle[i].text);
    }
    return prüfung_ergebnis_erfolg();
}

// sss-fja: Ein Wert ohne Anfangswert muss null als gültigen Wert haben, sonst muss er vor dem Lesen zugewiesen sein
Prüfung_Ergebnis
semantik_prüfer_wert_vor_lesen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
#define QW_K \
    "S || schablone { z | *G32. n | G32. }\n" \
    "T || schablone { s | S. k | *G32. }\n" \
    "Id || (x | G32) -> G32 { ergo x. }\n" \
    "Ok || schablone { f | (G32) -> G32 = Id. }\n" \
    "FüS || (p | *S) { }\n" \
    "PM || schablone { z | *G32. }\n" \
    "impl PM { Init || (*ego) { } }\n" \
    "W || variante { A = 5. B = 6. }\n" \
    "g | G32 = 1.\n"
    // Gültig: keine Meldung
    static const char* const gültig[] = {
        "Ausführen || (c | Bool) -> G32 { a | G32 = 1. b | G32 = 2. x | *G32. wenn c { x = &a. } sonst { x = &b. } ergo *x. }",
        "Ausführen || () -> G32 { a | G32 = 1. x | *G32. x = &a. ergo *x. }",
        "Ausführen || (c | Bool) -> G32 { a | G32 = 1. b | G32 = 2. x | *G32. weiche c { wahr => { x = &a. } unwahr => { x = &b. } } ergo *x. }",
        "Ausführen || (c | Bool) -> G32 { a | G32 = 1. x | *G32. wenn c { ergo 0. } x = &a. ergo *x. }",
        "Ausführen || () -> G32 { a | G32 = 1. x | *G32. solange wahr { x = &a. raus. } ergo *x. }",
        "Ausführen || () -> G32 { a | G32 = 1. s | S. s/z = &a. ergo *s/z + s/n. }",
        "Ausführen || () -> G32 { a | G32 = 1. t | T. t/s/z = &a. t/k = &a. ergo *t/s/z + *t/k. }",
        "Ausführen || () -> G32 { a | G32 = 1. s | S. s = { /z = &a }. ergo *s/z. }",
        "Ausführen || () -> G32 { x | *G32 = undefiniert. ergo 0. }",
        "Ausführen || () -> G32 { x | *G32. ergo 0. }",
        "Ausführen || () -> G32 { o | Ok. ergo o/f(1). }",
        "Ausführen || () -> G32 { w | W. weiche w { /A => { ergo 1. } /B => { ergo 2. } } }",
        "Ausführen || () -> G32 { a | [3]G32. a[0] = 1. ergo a[0]. }",
        "Ausführen || () -> G32 { a | G32 = 1. s | S. s/z = &a. t | S = s. ergo *t/z. }",
        ("F || (p | *G32) -> (*G32; G32) { ergo p; 1. }\n"
         "Ausführen || () -> G32 { a | G32 = 1. x | *G32. n | G32. x; n = F(&a). ergo n. }"),
    };
    for (size_t i = 0; i < sizeof(gültig) / sizeof(gültig[0]); ++i)
    {
        char* text = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, 512 + strlen(gültig[i]));
        snprintf(text, 512 + strlen(gültig[i]), "%s%s\n", QW_K, gültig[i]);
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(text));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
        if (bis_feld_anzahl(sem->diagnostik->meldungen) != 0)
        {
            fprintf(stderr, "\n  gültiger Fall %zu: %.*s\n", i, (int)strlen(gültig[i]), gültig[i]);
        }
        TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), "Gültiger Fall darf nichts melden");
    }

    // Fehler: null ist kein gültiger Wert, oder die Zuweisung fehlt auf einem Weg
    static const char* const fehler[] = {
        "Ausführen || () -> G32 { x | *G32. ergo *x. }",
        "Ausführen || (c | Bool) -> G32 { a | G32 = 1. x | *G32. wenn c { x = &a. } ergo *x. }",
        "Ausführen || () -> G32 { a | G32 = 1. x | *G32. solange unwahr { x = &a. } ergo *x. }",
        "Ausführen || () -> G32 { a | G32 = 1. s | S. s/n = 3. ergo *s/z. }",
        "Ausführen || () -> G32 { s | S. t | S = s. ergo 0. }",
        "Ausführen || () -> G32 { a | G32 = 1. t | T. t/s/z = &a. ergo *t/k. }",
        "Ausführen || () -> G32 { a | [2]*G32. a[0] = &g. ergo *a[0]. }",
        "Ausführen || () -> G32 { x | *G32. <ende>. ergo 0. }",
        "Ausführen || () -> G32 { s | S = { /n = 1 }. ergo 0. }",
        "Ausführen || () -> G32 { s | S = {}. ergo 0. }",
        "Ausführen || () -> G32 { a | [2]*G32 = { &g }. ergo 0. }",
        "F || (?T | typ) { x | T. y |= x. }\nAusführen || () -> G32 { F(*G32). ergo 0. }",
        "Ausführen || () -> G32 { x | *G32 = nichts. ergo 0. }",
    };
    for (size_t i = 0; i < sizeof(fehler) / sizeof(fehler[0]); ++i)
    {
        char* text = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, 512 + strlen(fehler[i]));
        snprintf(text, 512 + strlen(fehler[i]), "%s%s\n", QW_K, fehler[i]);
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(text));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
        if (bis_feld_anzahl(sem->diagnostik->meldungen) == 0)
        {
            fprintf(stderr, "\n  Fehlerfall %zu: %.*s\n", i, (int)strlen(fehler[i]), fehler[i]);
        }
        TEST_ANNAHME(bis_feld_anzahl(sem->diagnostik->meldungen) >= 1, "Dieser Fall muss einen Fehler melden");
    }

    // Globale Variablen brauchen einen Wert, wenn null ungültig ist
    static const char* const global[] = {
        "x | *G32.\nAusführen || () -> G32 { ergo 0. }\n",
        "S || schablone { z | *G32. }\nx | S.\nAusführen || () -> G32 { ergo 0. }\n",
        "x | (G32) -> G32.\nAusführen || () -> G32 { ergo 0. }\n",
    };
    for (size_t i = 0; i < sizeof(global) / sizeof(global[0]); ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text((char*)global[i]));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
            "Globale Variable ohne Wert muss einen Fehler melden");
    }

    // `&x` und Methodenaufrufe vor der Zuweisung: Warnung, kein Fehler; danach gilt `x` als zugewiesen
    static const char* const warnung[] = {
        "Ausführen || () -> G32 { s | S. FüS(&s). ergo 0. }",
        "Ausführen || () -> G32 { s | S. FüS(&s). ergo s/n. }",
        "Ausführen || () -> G32 { p | PM. p/Init(). ergo 0. }",
        "Ausführen || () -> G32 { a | [2]S. FüS(&a[1]). ergo 0. }",
    };
    for (size_t i = 0; i < sizeof(warnung) / sizeof(warnung[0]); ++i)
    {
        char* text = schöpfer->pspeicher->Anfordern(schöpfer->pspeicher, 512 + strlen(warnung[i]));
        snprintf(text, 512 + strlen(warnung[i]), "%s%s\n", QW_K, warnung[i]);
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(text));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_IST_NICHT_NULL(sem, "Semantik fehlgeschlagen");
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_ADRESSE_VOR_WERT),
            "Adresse vor der Zuweisung muss warnen");
        TEST_ANNAHME_GL_G32(0, spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
            "Adresse vor der Zuweisung ist nur eine Warnung");
    }
#undef QW_K

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_vertrag_impl_und_generiks_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Gueltige Kombination: vertrag, Super-Vertrag, Default-Methode, impl, dyn, Generics, typ-Alias
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Ganz || typ = G32.\n"
        "Gleich || vertrag { IstGleich || (*ego; andere | *Ego) -> Bool. }\n"
        "Ordnung || vertrag | Gleich {\n"
        "    Vergleiche || (*ego; andere | *Ego) -> G32.\n"
        "    IstKleiner || (*ego; andere | *Ego) -> Bool { ergo ego/Vergleiche(andere) < 0. }\n"
        "}\n"
        "Anzeige || vertrag { Zahl || (*ego) -> G32. }\n"
        "Punkt || schablone { x | Ganz. y | Ganz. }\n"
        "impl Punkt {\n"
        "    Neu || (x | G32; y | G32) -> Ego { ergo { /x = x; /y = y }. }\n"
        "}\n"
        "impl Gleich für Punkt { IstGleich || (*ego; andere | *Ego) -> Bool { ergo ego/x == andere/x. } }\n"
        "impl Ordnung für Punkt { Vergleiche || (*ego; andere | *Ego) -> G32 { ergo ego/x - andere/x. } }\n"
        "impl Anzeige für Punkt { Zahl || (*ego) -> G32 { ergo ego/x + ego/y. } }\n"
        "Option[T] || variante { Nichts. Etwas | T. }\n"
        "Tausche || (a | *?T; b | *T) { tmp |= *a. *a = *b. *b = tmp. }\n"
        "Ausführen || () -> G32 {\n"
        "    p |= Punkt/Neu(3; 4).\n"
        "    d | *dyn Anzeige = &p.\n"
        "    o | Option[G32] = Option[G32]/Etwas(5).\n"
        "    a | G32 = 1. b | G32 = 2. Tausche(&a; &b).\n"
        "    ergo d/Zahl() + a.\n"
        "}\n"));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem1, "Semantik fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem1->diagnostik->meldungen),
        "Gueltige vertrag/impl/dyn/Generics duerfen keine Fehler melden");

    // 2. Fehlende Pflicht-Methode & fehlender Super-Vertrag -> SPF_FEHLER_KENNUNG_VERTRAG_FEHLER
    SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Gleich || vertrag { IstGleich || (*ego; andere | *Ego) -> Bool. }\n"
        "Ordnung || vertrag | Gleich { Vergleiche || (*ego; andere | *Ego) -> G32. }\n"
        "Ding || schablone { a | G32. }\n"
        "impl Ordnung für Ding {}\n"
        "Ausführen || () -> G32 { ergo 0. }\n"));
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_VERTRAG_FEHLER),
        "Fehlende Pflicht-Methode und Super-Vertrag muessen Vertragsfehler melden");

    // 2b. Super-Vertrag: die impl darf ihn nicht selbst erfüllen, die verlangte darf überall stehen
    #define SUPER_KOPF "A || vertrag { a || (*ego) -> G32. }\n" \
                       "B || vertrag | A { b || (*ego) -> G32. }\n" \
                       "C || vertrag | B { c || (*ego) -> G32. }\n" \
                       "D || schablone { x | G32. }\n" \
                       "Box[T] || schablone { w | T. }\n"
    #define SUPER_A "impl A für D { a || (*ego) -> G32 { ergo 1. } }\n"
    #define SUPER_B "impl B für D { b || (*ego) -> G32 { ergo 2. } }\n"
    #define SUPER_C "impl C für D { c || (*ego) -> G32 { ergo 3. } }\n"
    #define BOX_A "impl[T] A für Box[T] { a || (*ego) -> G32 { ergo 1. } }\n"
    #define BOX_B "impl[T] B für Box[T] { b || (*ego) -> G32 { ergo 2. } }\n"
    #define SUPER_NUTZE "Nutze || (k | *Box[D]) -> G32 { ergo k/b(). }\n"
    #define SUPER_ENDE "Ausführen || () -> G32 { ergo 0. }\n"
    static const struct { char* quelle; g32 fehler; } super_fälle[] = {
        { SUPER_KOPF SUPER_B SUPER_ENDE, 1 },
        { SUPER_KOPF SUPER_B SUPER_A SUPER_ENDE, 0 },
        // Je fehlende Stufe genau eine Meldung
        { SUPER_KOPF SUPER_C SUPER_ENDE, 1 },
        { SUPER_KOPF SUPER_C SUPER_B SUPER_ENDE, 1 },
        { SUPER_KOPF SUPER_C SUPER_A SUPER_ENDE, 1 },
        { SUPER_KOPF SUPER_C SUPER_B SUPER_A SUPER_ENDE, 0 },
        // Generisch: je Ausprägung geprüft, die Vorlage des Super-Vertrags darf später stehen
        { SUPER_KOPF BOX_B SUPER_NUTZE SUPER_ENDE, 1 },
        { SUPER_KOPF BOX_B BOX_A SUPER_NUTZE SUPER_ENDE, 0 },
        { SUPER_KOPF BOX_B "impl A für Box[D] { a || (*ego) -> G32 { ergo 1. } }\n" SUPER_NUTZE SUPER_ENDE, 0 },
        // Bedingte impl des Super-Vertrags: nur dort erfüllt, wo die Bedingung gilt
        { SUPER_KOPF BOX_B "impl[T] A für Box[T] wobei T | A { a || (*ego) -> G32 { ergo 1. } }\n"
          SUPER_NUTZE SUPER_ENDE, 1 },
        { SUPER_KOPF BOX_B "impl[T] A für Box[T] wobei T | A { a || (*ego) -> G32 { ergo 1. } }\n"
          SUPER_A SUPER_NUTZE SUPER_ENDE, 0 },
        // Offene Parameter in der Definitionsprüfung sind noch kein Fehler
        { SUPER_KOPF BOX_B BOX_A "Innen || (k | *Box[?T]) -> G32 { ergo k/b(). }\n" SUPER_ENDE, 0 },
    };
    for (g32 i = 0; i < (g32)(sizeof(super_fälle) / sizeof(super_fälle[0])); ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(super_fälle[i].quelle));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_GL_G32(super_fälle[i].fehler, bis_feld_anzahl(sem->diagnostik->meldungen), super_fälle[i].quelle);
    }
    // 2c. Hinter `*dyn` (sss-k537); was gilt, prüft t/stdlib/dyn_obervertrag.sss
    #define DYN_KOPF "X || vertrag { Name || (*ego) -> G32. }\n" \
                     "Y || vertrag { Name || (*ego) -> G32. }\n" \
                     "Beide || vertrag | X ∧ Y { }\n" \
                     "Fest || vertrag { Neu || () -> Ego. Zeig || (*ego) -> G32. }\n" \
                     "Unter || vertrag | Fest { Drei || (*ego) -> G32. }\n" \
                     "Option[T] || variante { Nichts. Etwas | T. }\n"
    static const struct { char* quelle; char* meldung; } dyn_fälle[] = {
        { DYN_KOPF "F || (d | *dyn Beide) -> G32 { ergo d/Name(). }\n" SUPER_ENDE,
          "Mehrdeutiger Methodenaufruf: »Name« steht in den Oberverträgen »X« und »Y«. Wandle vorher in einen davon um: "
          "x | *dyn X = …" },
        { DYN_KOPF "F || (d | *dyn Unter) -> G32 { ergo d/Zeig(). }\n" SUPER_ENDE,
          "»Zeig« steht im Obervertrag »Fest«, und den gibt es nicht als dyn: Vertrag mit Wert-ego oder statischer Methode "
          "ist nicht objektsicher für dyn." },
        { DYN_KOPF "F || (d | *dyn Beide) -> G32 { ergo d/Fehlt(). }\n" SUPER_ENDE,
          "Methode ist im dyn-Vertrag nicht vorhanden." },
        // Abwärts, quer und in einer Option wandelt nichts
        { DYN_KOPF "F || (d | *dyn X) -> *dyn Beide { ergo d. }\n" SUPER_ENDE, NULL },
        { DYN_KOPF "F || (d | *dyn X) -> *dyn Y { ergo d. }\n" SUPER_ENDE, NULL },
        { DYN_KOPF "F || (d | Option[*dyn Beide]) -> Option[*dyn X] { ergo d. }\n" SUPER_ENDE, NULL },
    };
    for (g32 i = 0; i < (g32)(sizeof(dyn_fälle) / sizeof(dyn_fälle[0])); ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(dyn_fälle[i].quelle));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(sem->diagnostik->meldungen), dyn_fälle[i].quelle);
        SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, 0);
        TEST_ANNAHME(dyn_fälle[i].meldung == NULL || bis_text_ist_gleich(m->fehler->text, bis_text(dyn_fälle[i].meldung)),
            dyn_fälle[i].quelle);
    }
    #undef DYN_KOPF
    // Beides erbt B von P. A erfüllen zwei Basen: Als Schranke zählt nur B, hinter `*dyn` fehlte die Tabelle von A
    #define ERBE_KOPF "A || vertrag { Eins || (*ego) -> G32. }\n" \
                      "B || vertrag | A { Zwei || (*ego) -> G32. }\n" \
                      "P || schablone { x | G32. }\n" \
                      "Q || schablone { y | G32. }\n" \
                      "impl A für P { Eins || (*ego) -> G32 { ergo 1. } }\n" \
                      "impl B für P { Zwei || (*ego) -> G32 { ergo 2. } }\n" \
                      "impl A für Q { Eins || (*ego) -> G32 { ergo 10. } }\n" \
                      "Beides || schablone { mit p | P. mit q | Q. }\n" \
                      "F || (b | *?T | B) -> G32 { ergo b/Zwei(). }\n"
    #define ERBE_EIGENE "impl Beides { Eins || (*ego) -> G32 { ergo 5. } }\n"
    #define ERBE_MELDUNG(V) "»Beides« passt nicht hinter »*dyn " V "«. Erfüllen mehrere eingebettete Schablonen diesen " \
                            "Vertrag oder einen seiner Oberverträge, braucht es dafür ein eigenes 'impl'."
    static const struct { char* quelle; char* meldung; } erbe_fälle[] = {
        { ERBE_KOPF ERBE_EIGENE "Ausführen || () -> G32 { b | Beides = {}. ergo F(&b). }", NULL },
        { ERBE_KOPF ERBE_EIGENE "Ausführen || () -> G32 { b | Beides = {}. d | *dyn B = &b. ergo 0. }", ERBE_MELDUNG("B") },
        { ERBE_KOPF ERBE_EIGENE "Ausführen || () -> G32 { b | Beides = {}. z | G32 = F(&b). d | *dyn A = &b. ergo 0. }",
          ERBE_MELDUNG("A") },
        { ERBE_KOPF "impl A für Beides { Eins || (*ego) -> G32 { ergo 7. } }\n"
          "Ausführen || () -> G32 { b | Beides = {}. d | *dyn B = &b. a | *dyn A = d. ergo 0. }", NULL },
    };
    for (g32 i = 0; i < (g32)(sizeof(erbe_fälle) / sizeof(erbe_fälle[0])); ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(erbe_fälle[i].quelle));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        g32 soll = erbe_fälle[i].meldung != NULL ? 1 : 0;
        TEST_ANNAHME_GL_G32(soll, bis_feld_anzahl(sem->diagnostik->meldungen), erbe_fälle[i].quelle);
        if (soll > 0)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, 0);
            TEST_ANNAHME(bis_text_ist_gleich(m->fehler->text, bis_text(erbe_fälle[i].meldung)), erbe_fälle[i].quelle);
        }
    }
    #undef ERBE_KOPF
    #undef ERBE_EIGENE
    #undef ERBE_MELDUNG
    #undef SUPER_KOPF
    #undef SUPER_A
    #undef SUPER_B
    #undef SUPER_C
    #undef BOX_A
    #undef BOX_B
    #undef SUPER_NUTZE
    #undef SUPER_ENDE

    // 3. Nicht objektsicherer Vertrag mit dyn (by-value Ego Rueckgabe) -> SPF_FEHLER_KENNUNG_VERTRAG_FEHLER
    SYN_asb_t* asb3 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Klonbar || vertrag { Klon || (*ego) -> Ego. }\n"
        "Nutze || (k | *dyn Klonbar) -> G32 { ergo 0. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"));
    SEM_t* sem3 = semantik_prüfer_semantik_ausführen(schöpfer, asb3, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem3->diagnostik, SPF_FEHLER_KENNUNG_VERTRAG_FEHLER),
        "Nicht objektsicherer Vertrag mit *dyn muss Vertragsfehler melden");

    // 4. Verletzte generische Vertragsschranke & Definition-Site-Pruefung -> SPF_FEHLER_KENNUNG_GENERIK_FEHLER
    SYN_asb_t* asb4 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Gleich || vertrag { IstGleich || (*ego; andere | *Ego) -> Bool. }\n"
        "Ohne || schablone { x | G32. }\n"
        "Prüfe || (a | *?T | Gleich; b | *T) -> Bool { ergo a/IstGleich(b). }\n"
        "Ungeschränkt || (a | *?T) -> G32 { ergo a/ExistiertNicht(). }\n"
        "Ausführen || () -> G32 {\n"
        "    o1 | Ohne = { /x = 1 }.\n"
        "    o2 | Ohne = { /x = 2 }.\n"
        "    Prüfe(&o1; &o2).\n"
        "    ergo 0.\n"
        "}\n"));
    SEM_t* sem4 = semantik_prüfer_semantik_ausführen(schöpfer, asb4, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem4->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
        "Verletzte Vertragsschranke und unbeschraenkter Methodenaufruf muessen Generik-Fehler melden");

    // 5. Mehrdeutiger Methodenaufruf ueber zwei Vertraege -> SPF_FEHLER_KENNUNG_VERTRAG_FEHLER
    SYN_asb_t* asb5 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "A || vertrag { Aktion || (*ego) -> G32. }\n"
        "B || vertrag { Aktion || (*ego) -> G32. }\n"
        "S || schablone { x | G32. }\n"
        "impl A für S { Aktion || (*ego) -> G32 { ergo 1. } }\n"
        "impl B für S { Aktion || (*ego) -> G32 { ergo 2. } }\n"
        "Ausführen || () -> G32 {\n"
        "    s | S = { /x = 0 }.\n"
        "    ergo s/Aktion().\n"
        "}\n"));
    SEM_t* sem5 = semantik_prüfer_semantik_ausführen(schöpfer, asb5, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem5->diagnostik, SPF_FEHLER_KENNUNG_VERTRAG_FEHLER),
        "Mehrdeutiger Methodenaufruf aus zwei Vertraegen muss Vertragsfehler melden");

    // 6. Die impl darf hinter der Signatur stehen, die die Schranke prüft (auch wenn sie selbst
    //    eine beschränkte Ausprägung als Ziel hat oder die Schablone sich selbst hinter Box nennt)
    static char* schranke_vor_impl[] = {
        "V || vertrag { W || (*ego) -> G32. }\n"
        "Box || [T | V] schablone { w | T. }\n"
        "Z || schablone { x | G32. }\n"
        "Lies || (b | *Box[Box[Z]]) -> G32 { ergo b/w/w/x. }\n"
        "impl V für Box[Z] { W || (*ego) -> G32 { ergo ego/w/x. } }\n"
        "impl V für Z { W || (*ego) -> G32 { ergo ego/x. } }\n"
        "Ausführen || () -> G32 { ergo 0. }\n",

        "V || vertrag { W || (*ego) -> G32. }\n"
        "Box || [T] schablone wobei T | V { w | T. }\n"
        "Z || schablone { x | G32. }\n"
        "Lies || (b | *Box[Z]) -> G32 { ergo b/w/W(). }\n"
        "impl V für Z { W || (*ego) -> G32 { ergo ego/x. } }\n"
        "Ausführen || () -> G32 { ergo 0. }\n",
    };
    for (g32 i = 0; i < 2; ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(schranke_vor_impl[i]));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen),
            "Eine spätere impl muss die Vertragsschranke in der Signatur erfüllen");
    }

    // 7. Die Suche nach der späteren impl meldet Unbekanntes nicht ein zweites Mal
    SYN_asb_t* asb7 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "V || vertrag { W || (*ego) -> G32. }\n"
        "Box || [T | V] schablone { w | T. }\n"
        "Z || schablone { x | G32. }\n"
        "Lies || (b | *Box[Z]) -> G32 { ergo 0. }\n"
        "impl V für Gibtsnicht { W || (*ego) -> G32 { ergo 1. } }\n"
        "impl V für Z { W || (*ego) -> G32 { ergo ego/x. } }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"));
    SEM_t* sem7 = semantik_prüfer_semantik_ausführen(schöpfer, asb7, true);
    TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(sem7->diagnostik->meldungen),
        "Unbekannter Zieltyp einer impl darf nur einmal gemeldet werden");

    // 8. Hinter Zeiger und Sicht darf ein Typ auf den zeigen, der ihn als Wert enthält (sss-2ul)
    static char* zeigerziele[] = {
        ("Box || [T] schablone { w | T. }\n"
        "K || schablone { b | *Box[K]. s | []Box[K]. m | [*]Box[K]. d | **Box[Box[K]]. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),

        ("K || schablone { b | *L. s | []L. }\n"
        "L || schablone { k | K. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),

        ("V || variante { leer. a | *W. }\n"
        "W || schablone { v | V. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),

        // Feste Felder hinter '*', auch als Typargument (sss-5jp)
        ("Box || [T] schablone { w | T. }\n"
        "K || schablone { a | *[3]L. b | *[2][3]L. c | *[3]K. d | *[2]Box[K]. e | *Box[[3]M]. f | Box[[3]M]. }\n"
        "L || schablone { k | K. }\n"
        "M || schablone { z | G32. q | *[2]K. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),
    };
    for (g32 i = 0; i < 4; ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(zeigerziele[i]));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen),
            "Ein Zeigerziel darf den umschließenden Typ als Wert enthalten");
    }

    // 9. Wird die zurückgestellte Ausprägung doch als Wert gebraucht, bleibt es ein Zyklus
    static char* zeigerziele_zyklus[] = {
        ("Box || [T] schablone { w | T. }\n"
        "K || schablone { b | *Box[K]. c | Box[K]. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),

        ("Box || [T] schablone { w | T. }\n"
        "K || schablone { b | *Box[K]. c | [3]Box[K]. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),

        ("K || schablone { b | *L. }\n"
        "L || schablone { k | K. j | L. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),

        ("K || schablone { a | *[3]L. b | [3]L. }\n"
        "L || schablone { k | K. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),

        ("K || schablone { a | *[3]K. b | [3]K. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),
    };
    for (g32 i = 0; i < 5; ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(zeigerziele_zyklus[i]));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT),
            "Ein Typ, der sich als Wert enthält, bleibt ein Fehler");
    }

    // 10. Ein `*Alias` in einem Kreis zeigt auf das Ziel des Alias, nicht auf einen Platzhalter (sss-6e3)
    static char* alias_kreise[] = {
        ("A || typ = L.\n"
        "L || schablone { k | K. z | G32. }\n"
        "K || schablone { b | *A. }\n"
        "Ausführen || () -> G32 { l | L = undefiniert. k | K = undefiniert. k/b = &l. ergo k/b/z. }\n"),

        ("A || typ = [3]L.\n"
        "L || schablone { k | K. z | G32. }\n"
        "K || schablone { b | *A. }\n"
        "Ausführen || () -> G32 { a | A = undefiniert. k | K = undefiniert. k/b = &a. ergo (*k/b)[1]/z. }\n"),

        // Generische Ausprägung und generischer Alias
        ("Box || [T] schablone { w | T. }\n"
        "Liste || [T] typ = Box[T].\n"
        "A || typ = Box[L].\n"
        "L || schablone { k | K. z | G32. }\n"
        "K || schablone { b | *A. n | *Liste[K]. }\n"
        "Ausführen || () -> G32 { a | A = undefiniert. k | K = undefiniert. k/b = &a. ergo k/b/w/z. }\n"),

        // Routinentypen brauchen die Layouts ihrer Parameter und Rückgabe nicht
        ("F || typ = (*L; [2]L) -> L.\n"
        "L || schablone { f | F. g | *F. }\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),
    };
    for (g32 i = 0; i < 4; ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(alias_kreise[i]));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen),
            "Ein Alias in einem Kreis über Zeiger ist zulässig");
    }

    // 11. Kreise nur aus Aliasen und Wert-Zyklen über einen Alias werden gemeldet
    static char* alias_zyklus[] = {
        "A || typ = A.\nAusführen || () -> G32 { ergo 0. }\n",
        "A || typ = *B.\nB || typ = *A.\nAusführen || () -> G32 { ergo 0. }\n",
        ("Box || [T] schablone { w | T. }\n"
        "A || typ = Box[*A].\n"
        "Ausführen || () -> G32 { ergo 0. }\n"),
        "A || typ = L.\nL || schablone { x | A. }\nAusführen || () -> G32 { ergo 0. }\n",
        "A || typ = [2]L.\nL || schablone { x | A. }\nAusführen || () -> G32 { ergo 0. }\n",
    };
    for (g32 i = 0; i < 5; ++i)
    {
        SYN_asb_t* asb = semantik_prüfer_asb_erstellen(schöpfer, bis_text(alias_zyklus[i]));
        SEM_t* sem = semantik_prüfer_semantik_ausführen(schöpfer, asb, true);
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem->diagnostik, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT),
            "Ein Alias-Kreis ohne Ende bleibt ein Fehler");
    }

    // 12. Jenseits von SEM_MAX_LAYOUT_KETTE warten Zeigerziele noch, während Rümpfe schon geprüft
    // werden: der Zugriff legt sie aus (sss-sax)
    enum { GLIEDER = SEM_MAX_LAYOUT_KETTE + 36 };
    static char kette[GLIEDER * 256];
    n64 länge = 0;
    for (g32 k = 0; k < GLIEDER; ++k)
    {
        char nachfolger[64] = "";
        char rumpf[128] = "ergo ego/v.";
        if (k + 1 < GLIEDER)
        {
            snprintf(nachfolger, sizeof(nachfolger), "n | *K%d[T]. m | [*]K%d[T]. ", k + 1, k + 1);
            snprintf(rumpf, sizeof(rumpf), "a |= *ego/n. b |= ego/m[0]. ergo a/v + b/v + (*ego/n)/v.");
        }
        länge += (n64)snprintf(kette + länge, sizeof(kette) - länge,
            "K%d || [T] schablone { %sv | G32. w | T. }\n"
            "impl[T] K%d[T] { Lies || (*ego) -> G32 { %s } }\n",
            k, nachfolger, k, rumpf);
    }
    snprintf(kette + länge, sizeof(kette) - länge,
        "Ausführen || () -> G32 { k | K0[N64] = undefiniert. ergo k/v. }\n");
    SYN_asb_t* asb_kette = semantik_prüfer_asb_erstellen(schöpfer, bis_text(kette));
    SEM_t* sem_kette = semantik_prüfer_semantik_ausführen(schöpfer, asb_kette, true);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_kette->diagnostik->meldungen),
        "Eine lange Kette aus Zeigerzielen muss vollständig ausgelegt werden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
semantik_prüfer_speicher_sicherheit_und_umgebung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Gueltige Kombination: [*]T, undefiniert, +%/-%/*%, annahme, unerreichbar,
    //    #umgebung, mit umgebung, Standardparameter = umgebung/..., explizite Konvertierung
    SYN_asb_t* asb1 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "#umgebung stufe | G32 = 2.\n"
        "Zähler || schablone { wert | G32. }\n"
        "impl Zähler {\n"
        "    Lesen || (*ego) -> G32 { ergo ego/wert. }\n"
        "    Erhöhen || (*ego) { ego/wert += 1. }\n"
        "}\n"
        "LiesStufe || (s | G32 = umgebung/stufe) -> G32 { ergo s. }\n"
        "Ausführen || () -> G32 {\n"
        "    k | G32 = 10.\n"
        "    a | [4]N8 = { 1; 2; 3; 4 }.\n"
        "    s | []N8 = a.\n"
        "    ks | []N8 = s.\n"
        "    pz | *G32 = &k.\n"
        "    mz | [*]N8 = s/daten.\n"
        "    m1 | [*]N8 = mz + 1.\n"
        "    u | G32 = undefiniert.\n"
        "    u = *pz + m1[0] + ks[0].\n"
        "    w | N8 = N8(255) +% N8(2) -% N8(1) *% N8(1).\n"
        "    annahme(u > 0).\n"
        "    z | Zähler = { /wert = 5 }.\n"
        "    r | G32 = z/Lesen().\n"
        "    mit umgebung/stufe = 7 {\n"
        "        r += LiesStufe().\n"
        "    }\n"
        "    wenn unwahr { unerreichbar. }\n"
        "    ergo r + G32(w).\n"
        "}\n"));
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(schöpfer, asb1, true);
    TEST_ANNAHME_IST_NICHT_NULL(sem1, "Semantik fehlgeschlagen");
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem1->diagnostik->meldungen),
        "Gueltige Speichersicherheit & Umgebung duerfen keine Fehler melden");

    // 2. Mutation von unveraenderlichem Parameter (auch ueber »mit«) -> SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT
    static char* const unveränderlich[] = {
        "F || (p | G32) -> G32 { p = 9. ergo p. }\nAusführen || () -> G32 { ergo F(4). }\n",
        "W || schablone { x | G32. }\nF || (w | W) { w/x = 9. }\nAusführen || () -> G32 { ergo 0. }\n",
        "F || (a | [2]G32) { a[0] = 9. }\nAusführen || () -> G32 { ergo 0. }\n",
        "W || schablone { x | G32. }\nF || (mit w | W) { x = 9. }\nAusführen || () -> G32 { ergo 0. }\n",
        "Ausführen || () -> G32 { a | [2]G32. für e | a { e = 1. } ergo 0. }\n",
    };
    for (n64 i = 0; i < sizeof(unveränderlich) / sizeof(unveränderlich[0]); ++i)
    {
        SYN_asb_t* asb2 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(unveränderlich[i]));
        SEM_t* sem2 = semantik_prüfer_semantik_ausführen(schöpfer, asb2, true);
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT),
            "Schreiben in einen unveraenderlichen Wert muss Speichersicherheits-Fehler melden");
    }

    // 3. Hinter Zeigern und Sichten darf immer geschrieben werden, auch wenn sie in einem Parameter stecken
    SYN_asb_t* asb3 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "W || schablone { z | *G32. s | []G32. }\n"
        "F || (w | W; p | *G32) { *w/z = 2. w/s[0] = 3. *p = 4. }\n"
        "Ausführen || () -> G32 {\n"
        "    x | G32 = 1.\n"
        "    a | [2]G32 = { 1; 2 }.\n"
        "    F({ /z = &x; /s = a }; &x).\n"
        "    ergo x.\n"
        "}\n"));
    SEM_t* sem3 = semantik_prüfer_semantik_ausführen(schöpfer, asb3, true);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem3->diagnostik->meldungen),
        "Schreiben ueber Zeiger und Sichten muss gueltig sein");

    // 4. Zeigerarithmetik / Indizierung auf Einzelzeiger *T und Null-Zeiger nichts -> SPEICHER_SICHERHEIT
    SYN_asb_t* asb4 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Ausführen || () -> G32 {\n"
        "    x | G32 = 5.\n"
        "    p | *G32 = &x.\n"
        "    q |= p + 1.\n"
        "    y |= p[0].\n"
        "    n | *G32 = nichts.\n"
        "    ergo y.\n"
        "}\n"));
    SEM_t* sem4 = semantik_prüfer_semantik_ausführen(schöpfer, asb4, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem4->diagnostik, SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT),
        "Zeigerarithmetik auf *T und Null-Zeiger muessen Speichersicherheits-Fehler melden");

    // 5. `konst` gibt es nicht: die Meldung nennt den Ausweg
    static char* const konst_quellen[] = {
        "Ausführen || () -> G32 { x | konst G32 = 1. ergo x. }\n",
        "Ausführen || () -> G32 { x | G32 = 1. p | *konst G32 = &x. ergo *p. }\n",
        "W || schablone { x | G32. }\nimpl W { L || (*konst ego) -> G32 { ergo ego/x. } }\nAusführen || () -> G32 { ergo 0. }\n",
    };
    for (n64 i = 0; i < sizeof(konst_quellen) / sizeof(konst_quellen[0]); ++i)
    {
        // die Meldung kommt aus dem Parser
        BIS_Feld(SPF_glied_t) glieder = semantik_prüfer_lex(schöpfer, bis_text(konst_quellen[i]));
        SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.sss"), glieder);
        (void)spf_syn_starten(syntax, 0);
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(syntax->diagnostik, SPF_FEHLER_KENNUNG_UNGÜLTIGE_SPEZIFIZIERUNG),
            "konst muss als ungueltige Spezifizierung gemeldet werden");
    }

    // 6. undefiniert ohne Typ -> SPEICHER_SICHERHEIT
    SYN_asb_t* asb6 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "Ausführen || () -> G32 {\n"
        "    u |= undefiniert.\n"
        "    ergo 0.\n"
        "}\n"));
    SEM_t* sem6 = semantik_prüfer_semantik_ausführen(schöpfer, asb6, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem6->diagnostik, SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT),
        "Typfreies undefiniert muss Fehler melden");

    // 7. Direktes Zuweisen an umgebung/feld ausserhalb von mit umgebung -> SPEICHER_SICHERHEIT
    SYN_asb_t* asb7 = semantik_prüfer_asb_erstellen(schöpfer, bis_text(
        "#umgebung stufe | G32 = 1.\n"
        "Ausführen || () -> G32 {\n"
        "    umgebung/stufe = 9.\n"
        "    ergo 0.\n"
        "}\n"));
    SEM_t* sem7 = semantik_prüfer_semantik_ausführen(schöpfer, asb7, true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem7->diagnostik, SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT),
        "Direkte Mutation von umgebung muss Speichersicherheits-Fehler melden");

    return prüfung_ergebnis_erfolg();
}

// Hängt `anzahl` Teile an; `%d` im Teil ist die laufende Nummer
static char*
semantik_prüfer_reihe(char* ziel, const char* teil, int anzahl)
{
    for (int i = 1; i <= anzahl; ++i)
    {
        ziel += sprintf(ziel, teil, i, i);
    }
    return ziel;
}

Prüfung_Ergebnis
semantik_prüfer_tiefengrenze_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer)
{
    (void)prüfer;
    static char quelle[1 << 18];

    // 1. Lange Ausdrücke: Operatoren hintereinander zählen nicht zur Tiefe (sss-da9)
    char* q = quelle + sprintf(quelle, "Ausführen || () -> G32 {\n    a | G32 = 1.\n    x | G32 = a");
    q = semantik_prüfer_reihe(q, " + a", SPF_SYNTAX_MAX_OPERATOREN);
    sprintf(q, ".\n    ergo x.\n}\n");
    SEM_t* sem1 = semantik_prüfer_semantik_ausführen(
        schöpfer, semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle)), true);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem1->diagnostik->meldungen), "Eine Operatorkette ist gültig");

    // Darüber genau eine Meldung, auch wenn erst Klammern oder die Bindungskraft die Tiefe ergeben
    static const char* const zu_viele[] = { " + a", " * a", " ∨ a == a" };
    for (n64 i = 0; i < sizeof(zu_viele) / sizeof(zu_viele[0]); ++i)
    {
        q = quelle + sprintf(quelle, "Ausführen || () -> G32 {\n    a | G32 = 1.\n    x |= ");
        q += sprintf(q, i == 2 ? "a == a" : "a");
        q = semantik_prüfer_reihe(q, zu_viele[i], i == 1 ? 600 : 10000);
        if (i == 1)
        {
            // links 600 tief, die Klammer rechts 500 und danach noch 600 Operatoren
            q += sprintf(q, " + (a");
            q = semantik_prüfer_reihe(q, " + a", 500);
            q += sprintf(q, ")");
            q = semantik_prüfer_reihe(q, " + a", 600);
        }
        sprintf(q, ".\n    ergo 0.\n}\n");
        BIS_Feld(SPF_glied_t) glieder = semantik_prüfer_lex(schöpfer, bis_text(quelle));
        SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text("test.sss"), glieder);
        (void)spf_syn_starten(syntax, 0);
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(syntax->diagnostik, SPF_FEHLER_KENNUNG_UNGÜLTIGER_AUSDRUCK),
            "Zu viele Operatoren müssen gemeldet werden");
        TEST_ANNAHME_GL_G32(1, bis_feld_anzahl(syntax->diagnostik.meldungen), "Eine Meldung genügt");
    }

    // 2. `sonst wenn` verschachtelt nicht
    q = quelle + sprintf(quelle, "Ausführen || () -> G32 {\n    x | G32 = 7.\n    wenn x == 0 { ergo 0. }\n");
    q = semantik_prüfer_reihe(q, "    sonst wenn x == %d { ergo %d. }\n", 150);
    sprintf(q, "    sonst { ergo 1. }\n}\n");
    SEM_t* sem2 = semantik_prüfer_semantik_ausführen(
        schöpfer, semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle)), true);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem2->diagnostik->meldungen), "150 'sonst wenn' sind gültig");

    // 3. Jede Ausprägung einer Routinenkette zählt ihre Tiefe für sich
    q = quelle;
    for (int i = 0; i < 60; ++i)
    {
        q += sprintf(q, "F%d || (x | ?T) -> T { ergo F%d(x). }\n", i, i + 1);
    }
    sprintf(q, "F60 || (x | ?T) -> T { ergo x. }\nAusführen || () -> G32 { ergo F0(G32(0)). }\n");
    SEM_t* sem3 = semantik_prüfer_semantik_ausführen(
        schöpfer, semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle)), true);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem3->diagnostik->meldungen), "60 Ausprägungen nacheinander sind gültig");

    // 4. Überlange Kette: eine verständliche Meldung
    q = quelle;
    for (int i = 0; i < 2000; ++i)
    {
        q += sprintf(q, "F%d || (x | ?T) -> T { ergo F%d(x). }\n", i, i + 1);
    }
    sprintf(q, "F2000 || (x | ?T) -> T { ergo x. }\nAusführen || () -> G32 { ergo F0(G32(0)). }\n");
    SEM_t* sem4 = semantik_prüfer_semantik_ausführen(
        schöpfer, semantik_prüfer_asb_erstellen(schöpfer, bis_text(quelle)), true);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem4->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
        "Überlange Ausprägungskette muss gemeldet werden");

    return prüfung_ergebnis_erfolg();
}

/* }}} */
