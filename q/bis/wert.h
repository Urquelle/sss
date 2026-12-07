#ifndef __BIS_WERT_H__
#define __BIS_WERT_H__

#include "bis/definitionen.h"
#include "bis/speicher.h"
#include "bis/text.h"

typedef enum BIS_wert_art_e
{
    BIS_WERT_ART_UNGÜLTIG = 0,
    BIS_WERT_ART_GANZZAHL,
    BIS_WERT_ART_DEZIMALZAHL,
    BIS_WERT_ART_WAHRHEITSWERT,
    BIS_WERT_ART_TEXT,
} BIS_wert_art_e;

typedef struct BIS_wert_t BIS_wert_t;
struct BIS_wert_t
{
    BIS_wert_art_e art;
    union
    {
        g32        wert_g32;
        g64        wert_g64;
        d32        wert_d32;
        d64        wert_d64;
        w32        wert_w32;
        BIS_text_t wert_txt;
        struct { g64 unten, oben; } wert_128; // unten deckt sich mit wert_g64
    };
};

BIS_wert_t* bis_wert_g32(BIS_speicher_t* speicher, g32 wert);
BIS_wert_t* bis_wert_g64(BIS_speicher_t* speicher, g64 wert);
BIS_wert_t* bis_wert_d32(BIS_speicher_t* speicher, d32 wert);
BIS_wert_t* bis_wert_d64(BIS_speicher_t* speicher, d64 wert);
BIS_wert_t* bis_wert_w32(BIS_speicher_t* speicher, w32 wert);
BIS_wert_t* bis_wert_text(BIS_speicher_t* speicher, BIS_text_t wert);

#endif
