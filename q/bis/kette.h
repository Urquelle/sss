#ifndef __BIS_KETTE_H__
#define __BIS_KETTE_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"

typedef struct BIS_kette_eintrag_t BIS_kette_eintrag_t;
typedef struct BIS_kette_t BIS_kette_t;

struct BIS_kette_eintrag_t
{
    void* daten;
    BIS_kette_eintrag_t* nachfolger;
    BIS_kette_eintrag_t* vorgänger;
};

struct BIS_kette_t
{
    BIS_kette_eintrag_t* stamm;
    BIS_kette_eintrag_t* ende;
    n32 anzahl_elemente;
};

void bis_kette_init(BIS_kette_t* kette);
n32 bis_kette_anzahl_elemente(BIS_kette_t kette);
w32 bis_kette_element_hinzufügen(BIS_speicher_t* speicher, BIS_kette_t* kette, void* daten);

#endif
