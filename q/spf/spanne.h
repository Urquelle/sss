#ifndef __SPF_SPANNE_H__
#define __SPF_SPANNE_H__

#include <stdio.h>

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "spf/zeichen.h"

typedef struct SPF_spanne_t SPF_spanne_t;
struct SPF_spanne_t
{
    SPF_zeichen_t von;
    SPF_zeichen_t bis;
    g32           länge;
};

SPF_spanne_t spf_spanne(void);
SPF_spanne_t spf_spanne_zeichen(SPF_zeichen_t von, SPF_zeichen_t bis);
SPF_spanne_t spf_spanne_kopie(SPF_spanne_t original);
SPF_spanne_t spf_spanne_bereich(SPF_spanne_t von, SPF_spanne_t bis);
void         spf_spanne_länge_berechnen(SPF_spanne_t *spanne);
int          spf_spanne_ist_leer(SPF_spanne_t spanne);
void         spf_spanne_ausgeben(SPF_spanne_t spanne, FILE *ausgabe);
BIS_text_t   spf_spanne_text_kopieren(BIS_speicher_t *speicher, SPF_spanne_t spanne);

#endif

