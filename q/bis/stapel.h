#ifndef __BIS_STAPEL_H__
#define __BIS_STAPEL_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"

#ifndef BIS_STAPEL_ANZAHL_ELEMENTE
#define BIS_STAPEL_ANZAHL_ELEMENTE 128
#endif

typedef struct BIS_stapel_t BIS_stapel_t;

struct BIS_stapel_t
{
    g64 element_größe;
    g32 anzahl_elemente;
    g32 max_kapazität;
    void* daten;
};

BIS_stapel_t bis_stapel(BIS_speicher_t* speicher, g64 element_größe);
void bis_stapel_rein(BIS_speicher_t* speicher, BIS_stapel_t* stapel, void* element);
void* bis_stapel_raus(BIS_stapel_t* stapel);
void* bis_stapel_schauen(BIS_stapel_t* stapel);
void bis_stapel_daten_kopieren(void* ziel, void* quelle, g64 größe);

#endif

