#ifndef __BIS_WERT_H__
#define __BIS_WERT_H__

#include "bis/definitionen.h"
#include "bis/text.h"
#include "bis/speicher.h"

typedef struct BIS_wert_t BIS_wert_t;
struct BIS_wert_t
{
    union
    {
        g32        wert_g32;
        d32        wert_d32;
        w32        wert_w32;
        BIS_text_t wert_txt;
    };
};

BIS_wert_t* bis_wert_g32(BIS_speicher_t* speicher, g32 wert);
BIS_wert_t* bis_wert_d32(BIS_speicher_t* speicher, d32 wert);
BIS_wert_t* bis_wert_w32(BIS_speicher_t* speicher, w32 wert);
BIS_wert_t* bis_wert_text(BIS_speicher_t* speicher, BIS_text_t wert);

#endif

