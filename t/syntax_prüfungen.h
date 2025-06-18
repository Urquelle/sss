#ifndef __QS_SYNTAX_H__
#define __QS_SYNTAX_H__

#include "kmp/glied.h"
#include "kmp/lexer.h"
#include "kmp/syntax.h"
#include "kmp/asb.h"

#include "makros.h"

typedef struct Syntax_Prüfer Syntax_Prüfer;
typedef Prüfung_Ergebnis (Syntax_Prüfung)(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);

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
BSS_Feld(KMP_glied_t) syntax_prüfer_lex(BSS_speicher_t* speicher, BSS_text_t eingabe);

KMP_syn_ausdruck_t* syntax_prüfer_ausdruck_einlesen(BSS_speicher_t* speicher, BSS_text_t eingabe);
KMP_syn_anweisung_t* syntax_prüfer_anweisung_einlesen(BSS_speicher_t* speicher, BSS_text_t eingabe);
KMP_syn_spezifizierung_t* syntax_prüfer_spezifizierung_einlesen(BSS_speicher_t* speicher, BSS_text_t eingabe);

void syntax_prüfer_ausdruck_aufräumen(KMP_syn_ausdruck_t* ausdruck);
void syntax_prüfer_anweisung_aufräumen(KMP_syn_anweisung_t* anweisung);
void syntax_prüfer_spezifizierung_aufräumen(KMP_syn_spezifizierung_t* spez);
void syntax_prüfer_glieder_aufräumen(BSS_Feld(KMP_glied_t) *glieder);
void syntax_prüfer_prüfung_ausführen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer, BSS_text_t name, Syntax_Prüfung* prüfung, FILE* ausgabe);
Prüfung_Ergebnis syntax_prüfer_ganzzahl_literal_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_dezimalzahl_literal_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_bezeichner_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_text_literal_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_binär_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_unär_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_klammer_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_index_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_eigenschaft_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_aufruf_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_reihe_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_import_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_ausführen_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_kompositum_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_routine_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_schablone_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_option_ausdruck_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_zuweisung_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_wenn_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_für_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_solange_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_weiter_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_raus_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_sprung_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_markierung_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_block_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_deklaration_variable_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_deklaration_routine_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_deklaration_routine_signatur_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_res_anweisung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_bezeichner_spezifizierung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_zeiger_spezifizierung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_feld_spezifizierung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
Prüfung_Ergebnis syntax_prüfer_routine_spezifizierung_prüfen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer);
void syntax_prüfer_alle_prüfungen_ausführen(BSS_speicher_t* speicher, Syntax_Prüfer* prüfer, FILE* ausgabe);

#endif

