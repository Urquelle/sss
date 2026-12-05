#ifndef __BIS_INTERN_H__
#define __BIS_INTERN_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"
#include "bis/tabelle.h"

typedef struct BIS_intern_t BIS_intern_t;

struct BIS_intern_t
{
    BIS_tabelle_t tabelle;
};

BIS_intern_t* bis_intern_erstellen(BIS_speicher_t* speicher);
void bis_intern_init(BIS_speicher_t* speicher, BIS_intern_t* intern, g32 anfangs_kapazität);

BIS_text_t bis_intern_bereich(BIS_speicher_t* speicher, BIS_intern_t* intern, const char* daten, g64 größe);
BIS_text_t bis_intern_text(BIS_speicher_t* speicher, BIS_intern_t* intern, BIS_text_t text);
BIS_text_t bis_intern_cstr(BIS_speicher_t* speicher, BIS_intern_t* intern, const char* text);

#endif
