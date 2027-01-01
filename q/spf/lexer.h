#ifndef __SPF_LEXER_H__
#define __SPF_LEXER_H__

#include "bis/intern.h"
#include "bis/segment_feld.h"
#include "spf/quelle.h"
#include "spf/spanne.h"
#include "spf/diagnostik.h"
#include "spf/glied.h"
#include "spf/schöpfer.h"

typedef struct SPF_lexer_t SPF_lexer_t;

struct SPF_lexer_t
{
    n32 index;
    BIS_text_t quelle;
    BIS_text_t inhalt;
    SPF_quelle_t* quelle_daten; // darauf verweisen die Spannen aller Glieder
    BIS_intern_t* intern;
    g64 nächste_glied_id;
    SPF_diagnostik_t diagnostik;
    // Erweiterungen dieser Datei ab der gelesenen Stelle (spf/erweiterung_syntax.c)
    BIS_SegmentFeld(struct SPF_datei_erweiterung_t*) aktive;
    g32 tiefe;   // Bereiche einer Erweiterung, die wieder SSS sind
    w32 vorlage; // `$1` ist ein Platzhalter
};

SPF_lexer_t* spf_lexer(BIS_speicher_t* speicher, BIS_text_t quelle, BIS_text_t inhalt);
BIS_Feld(SPF_glied_t*) spf_lexer_starten(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, g32 position);

SPF_zeichen_t spf_lexer_nächstes_zeichen(SPF_lexer_t* lexer, g16 versatz /* = 0*/);
SPF_zeichen_t spf_lexer_weiter(SPF_lexer_t* lexer, g32 anzahl /* = 1*/);
void spf_lexer_leerzeichen_einlesen(SPF_lexer_t* lexer);

w32 spf_lexer_glied_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t z);
void spf_lexer_einfaches_glied_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, g32 art, SPF_zeichen_t anfang);
void spf_lexer_punkt_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_doppelpunkt_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_balken_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_plus_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_minus_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_stern_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_prozent_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_raute_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_ausrufezeichen_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_zuweisung_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_kleinerals_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_größerals_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_text_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_bezeichner_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_zahl_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);
void spf_lexer_ende_einlesen(BIS_speicher_t* speicher, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder, SPF_zeichen_t anfang);

#endif

