#ifndef __BIS_TEXT_H__
#define __BIS_TEXT_H__

#include "bis/definitionen.h"
#include <stdio.h>

typedef struct BIS_text_t BIS_text_t;
struct BIS_text_t
{
    char* daten;
    g64 größe;
    g64 länge;
};

BIS_text_t bis_text(char *text);
g64 bis_text_größe(BIS_text_t text);
g64 bis_text_char_größe(char* text);
g64 bis_text_länge(BIS_text_t text);
w32 bis_text_ist_gleich(BIS_text_t links, BIS_text_t rechts);
g32 bis_text_utf8_dekodieren(BIS_text_t text, g8 *daten);
g32 bis_text_utf8_zeichen_größe(char* text);
void bis_text_ausgeben(BIS_text_t text, FILE* ausgabe);

#endif

