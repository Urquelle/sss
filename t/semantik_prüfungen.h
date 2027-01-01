#ifndef __QS_SEMANTIK_PRÜFUNGEN_H__
#define __QS_SEMANTIK_PRÜFUNGEN_H__

#include "spf/glied.h"
#include "spf/lexer.h"
#include "spf/syntax.h"
#include "spf/semantik.h"
#include "spf/asb.h"

#include "makros.h"

typedef struct Semantik_Prüfer Semantik_Prüfer;
typedef Prüfung_Ergebnis (Semantik_Prüfung)(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);

struct Semantik_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

char* FEHLER_SEMANTIK_VARIABLE_NICHT_GEFUNDEN    = "Variable nicht gefunden";
char* FEHLER_SEMANTIK_ROUTINE_NICHT_GEFUNDEN = "Routine nicht gefunden";
char* FEHLER_SEMANTIK_DATENTYP_INKOMPATIBEL = "Datentypen inkompatibel";
char* FEHLER_SEMANTIK_ZIRKULÄR            = "Zirkuläre Abhängigkeit";
char* FEHLER_SEMANTIK_HAUPTMETHODE_FEHLT  = "Hauptmethode fehlt";
char* FEHLER_SEMANTIK_UNBEKANNTER_AUSDRUCK  = "Unbekannter Ausdruck";
char* FEHLER_SEMANTIK_UNBEKANNTE_ANWEISUNG  = "Unbekannte Anweisung";
char* FEHLER_SEMANTIK_DATENTYP_UNVOLLSTÄNDIG = "Datentyp nicht Abgeschlossen";

Semantik_Prüfer semantik_prüfer(void);
BIS_Feld(SPF_glied_t) semantik_prüfer_lex(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe);
SYN_asb_t* semantik_prüfer_asb_erstellen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe);
SEM_t* semantik_prüfer_semantik_ausführen(SPF_schöpfer_t* schöpfer, SYN_asb_t* asb, bool mit_hauptmethode);

void semantik_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer, FILE* ausgabe);
void semantik_prüfer_prüfung_ausführen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer, BIS_text_t name, Semantik_Prüfung* prüfung, FILE* ausgabe);

Prüfung_Ergebnis semantik_prüfer_variable_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_variable_mit_initialisierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_routine_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_routine_mit_parameter_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_routine_mit_rückgabe_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_routine_mit_rumpf_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_hauptmethode_vorhanden_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_hauptmethode_fehlt_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_ganzzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_dezimalzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_text_literal_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_binär_addition_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_binär_subtraktion_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_binär_multiplikation_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_binär_vergleich_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_unär_minus_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_unär_nicht_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_zuweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_zuweisung_inkompatibel_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_wenn_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_solange_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_für_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_res_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_schablone_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_option_deklaration_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_kompositum_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_eigenschaft_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_aufruf_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_aufruf_falsche_parameteranzahl_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_index_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_weiter_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_raus_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_weiche_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_res_falscher_rückgabetyp_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_block_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_zeiger_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_feld_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_routine_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_bekannter_datentyp_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_unbekannter_datentyp_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_scope_variablen_bekannt_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_scope_variablen_nicht_bekannt_ausserhalb_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_scope_innere_äussere_variablen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_vor_verwendung_nicht_deklariert_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_markierungen_speicher_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_für_ohne_index_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_schablonen_kreislauf_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_kompositum_doppelte_eigenschaft_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_instanzen_kein_gemeinsames_state_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_asb_zeiger_nach_analyse_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_transformator_asb_zeiger_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_viele_anweisungen_kein_abbruch_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_unwahr_und_negation_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_diagnostik_ungültiger_ausdruck_und_löschen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_gemischtes_kompositum_kein_absturz_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_datentypen_kompatibel_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_schablone_layout_alignment_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_vorwärtsaufruf_und_klammer_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_zone_über_suche_false_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_lvalue_und_rückgabe_kontrolle_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_sprungmarken_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_sicht_aus_liste_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_feld_aus_kurzformen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_literal_zu_viele_elemente_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_option_varianten_und_eigenschaft_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_variante_layout_und_fehler_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_weiche_erschöpfung_und_muster_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_schiebeoperatoren_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_weiche_warnungen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_mehrfach_rückgabe_und_oder_ergo_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_mitglieder_verdecken_nichts_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_wert_vor_lesen_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_vertrag_impl_und_generiks_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_speicher_sicherheit_und_umgebung_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);
Prüfung_Ergebnis semantik_prüfer_tiefengrenze_prüfen(SPF_schöpfer_t* schöpfer, Semantik_Prüfer* prüfer);

#endif
