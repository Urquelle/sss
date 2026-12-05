#ifndef __SPF_FEHLER_H__
#define __SPF_FEHLER_H__

#include "bis/speicher.h"
#include "bis/definitionen.h"
#include "bis/text.h"

typedef enum SPF_diagnostik_schwere_e
{
    SPF_DIAGNOSTIK_SCHWERE_FEHLER  = 0,
    SPF_DIAGNOSTIK_SCHWERE_WARNUNG = 1,
    SPF_DIAGNOSTIK_SCHWERE_HINWEIS = 2,
} SPF_diagnostik_schwere_e;

typedef struct SPF_fehler_t SPF_fehler_t;
struct SPF_fehler_t
{
    BIS_text_t text;
    g32 kennung;
    SPF_diagnostik_schwere_e schwere;
};

SPF_fehler_t* spf_fehler(BIS_speicher_t* speicher, BIS_text_t text, g32 kennung);
SPF_fehler_t* spf_fehler_mit_schwere(BIS_speicher_t* speicher, BIS_text_t text, g32 kennung, SPF_diagnostik_schwere_e schwere);

#endif

