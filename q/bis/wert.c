#include "bis/wert.h"

#include <string.h>

BIS_wert_t*
bis_wert_g32(BIS_speicher_t* speicher, g32 wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));
    memset(erg, 0, sizeof(BIS_wert_t));
    erg->art = BIS_WERT_ART_GANZZAHL;
    erg->wert_g64 = (g64)wert;
    return erg;
}

BIS_wert_t*
bis_wert_g64(BIS_speicher_t* speicher, g64 wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));
    memset(erg, 0, sizeof(BIS_wert_t));
    erg->art = BIS_WERT_ART_GANZZAHL;
    erg->wert_g64 = wert;
    return erg;
}

BIS_wert_t*
bis_wert_d32(BIS_speicher_t* speicher, d32 wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));
    memset(erg, 0, sizeof(BIS_wert_t));
    erg->art = BIS_WERT_ART_DEZIMALZAHL;
    erg->wert_d64 = (d64)wert;
    return erg;
}

BIS_wert_t*
bis_wert_d64(BIS_speicher_t* speicher, d64 wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));
    memset(erg, 0, sizeof(BIS_wert_t));
    erg->art = BIS_WERT_ART_DEZIMALZAHL;
    erg->wert_d64 = wert;
    return erg;
}

BIS_wert_t*
bis_wert_w32(BIS_speicher_t* speicher, w32 wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));
    memset(erg, 0, sizeof(BIS_wert_t));
    erg->art = BIS_WERT_ART_WAHRHEITSWERT;
    erg->wert_w32 = wert;
    return erg;
}

BIS_wert_t*
bis_wert_text(BIS_speicher_t* speicher, BIS_text_t wert)
{
    BIS_wert_t* erg = speicher->Anfordern(speicher, sizeof(BIS_wert_t));
    memset(erg, 0, sizeof(BIS_wert_t));
    erg->art = BIS_WERT_ART_TEXT;
    erg->wert_txt = wert;
    return erg;
}
