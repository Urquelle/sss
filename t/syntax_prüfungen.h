#ifndef __QS_SYNTAX_H__
#define __QS_SYNTAX_H__

#include "spf/glied.h"
#include "spf/lexer.h"
#include "spf/syntax.h"
#include "spf/asb.h"

#include "makros.h"

typedef struct Syntax_Prüfer Syntax_Prüfer;
typedef Prüfung_Ergebnis (Syntax_Prüfung)(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);

struct Syntax_Prüfer
{
    int prüfungen_ausgeführt;
    int prüfungen_bestanden;
};

char* FEHLER_PARSEN_AUSDRUCK        = "Fehler beim Parsen des Ausdrucks";
char* FEHLER_PARSEN_ANWEISUNG       = "Fehler beim Parsen der Anweisung";
char* FEHLER_PARSEN_SPEZIFIZIERUNG  = "Fehler beim Parsen der Spezifizierung";
char* FEHLER_FALSCHER_AUSDRUCKSTYP  = "Falscher Ausdruckstyp";
char* FEHLER_FALSCHER_ANWEISUNGSTYP = "Falscher Anweisungstyp";

Syntax_Prüfer syntax_prüfer(void);
BIS_Feld(SPF_glied_t) syntax_prüfer_lex(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe);

SYN_knoten_t* syntax_prüfer_ausdruck_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe);
SYN_knoten_t* syntax_prüfer_anweisung_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe);
SYN_knoten_t* syntax_prüfer_spezifizierung_einlesen(SPF_schöpfer_t* schöpfer, BIS_text_t eingabe);

void syntax_prüfer_ausdruck_aufräumen(SYN_knoten_t* ausdruck);
void syntax_prüfer_anweisung_aufräumen(SYN_knoten_t* anweisung);
void syntax_prüfer_spezifizierung_aufräumen(SYN_knoten_t* spez);
void syntax_prüfer_glieder_aufräumen(BIS_Feld(SPF_glied_t) *glieder);
void syntax_prüfer_prüfung_ausführen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer, BIS_text_t name, Syntax_Prüfung* prüfung, FILE* ausgabe);
Prüfung_Ergebnis syntax_prüfer_ganzzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_dezimalzahl_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_bezeichner_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_text_literal_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_binär_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_unär_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_klammer_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_index_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_eigenschaft_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_aufruf_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_reihe_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_import_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_ausführen_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_kompositum_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_routine_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_schablone_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_option_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_zuweisung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_wenn_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_für_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_solange_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_weiter_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_raus_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_sprung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_markierung_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_block_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_deklaration_variable_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_deklaration_routine_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_deklaration_routine_signatur_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_res_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_ausgabe_anweisung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_bezeichner_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_zeiger_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_feld_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_routine_spezifizierung_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_pratt_präzedenz_und_postfix_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_logik_und_klammer_eindeutig_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_mehrfach_deklaration_und_für_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_fehler_erholung_und_ereignisse_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_fehlender_ausdruck_prüfen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer);
void syntax_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Syntax_Prüfer* prüfer, FILE* ausgabe);

#endif

